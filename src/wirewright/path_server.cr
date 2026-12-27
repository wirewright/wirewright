module Ww
  # A polling, in-memory API for accessing the file system.
  #
  # NOTE: This API will (probably!) work fine as long as you have many
  # small files, several large ones, or both. If everything adds up to maybe
  # <512MB you're fine, although the true limit is how much RAM the user machine
  # has. However, if you're trying to read large files, you should use something
  # else. This is an *in-memory* API so all files will be loaded into memory,
  # sometimes sparingly, their hashes computed, and so on. This will be very
  # expensive for large files and you'll be bounded by RAM.
  #
  # NOTE: We explicitly refuse to load files larger than `SAFE_FILE_BYTESIZE`.
  #
  # The main design goal of `PathServer` is to make calls to `converge` and `view`
  # very cheap, so that you can call the millions of times per second. The rest
  # of the design falls out naturally out of this.
  #
  # So what you're looking at is a state synchronization engine (in-memory cache vs.
  # file system) with eventual consistency on both the read and write end. So
  # when you call `converge` to write a file we can't guarantee you'll see it on
  # disk the next instant, but if you call it many times the probability rises,
  # and if you wait until `view` reports your file exists with the content you
  # wanted it to have, then everything is OK and the write is a success.
  #
  # Metaphorically speaking, you can't know your arms really moved (file system
  # state changed) after you commanded them to (`converge`) until you see it happen
  # with your eyes (`view`).
  #
  # NOTE: Unfortunately, PathServer won't and can't fix the mess that the dominant OS/file
  # system designs/abstractions are. In a sense, it's the opposite; PathServer is almost
  # designed to exaggerate them. In particular, there is always the chance of a race. So
  # for example, when you `read`, you actually aren't guaranteed to get the full file
  # due to mid-read writes. Even though we have light protections for mid-read writes,
  # making them exceedingly rare even in degenerate cases (e.g. spam writing while PathServer
  # is trying to read) -- we actually never know what a "full file" even is. The moment
  # PathServer decides to read, someone else may decide to write to the same file, and
  # so on. Moreover, between PathServer's decision to read and PathMonitor's notification
  # that a path changed, we have an arbitrary amount of time, and during that time, someone
  # may have done something. I doubt there is a good solution for this in general, other
  # than designing one's own file system and OS, but that never ends well regardless of one's
  # intentions. All in all, we can only decrease the probability of something mid-read
  # write happening on our end, by rejecting suspicious stuff aggressively.
  #
  # DEPRECATED: Use `PathService` instead.
  module PathServer
    extend self

    Log = ::Log.for(self)

    alias Fact = IsFile | IsDir | FileEntryFact | DirEntryFact

    defrecord IsFile, content : Term::Blob
    defrecord IsDir

    alias FileEntryFact = FilePresent | FileAbsent

    defrecord FilePresent, name : String
    defrecord FileAbsent, name : String

    alias DirEntryFact = DirPresent | DirAbsent

    defrecord DirPresent, name : String
    defrecord DirAbsent, name : String

    alias Listing = DirListing | FileListing | LargeFileListing

    defrecord DirListing, timestamp : Time, entries : Array(DirListingEntry)
    defrecord FileListing, timestamp : Time, content : Term::Blob
    defrecord LargeFileListing, timestamp : Time, digest : Bytes, bytesize : Int64

    alias DirListingEntry = FileEntry | DirEntry

    defrecord FileEntry, path : NormalPath, timestamp : Time
    defrecord DirEntry, path : NormalPath, timestamp : Time

    # Returns `true` if two facts *a* and *b* contradict each other.
    private def contradicts?(a : Fact, b : Fact) : Bool
      return false if a == b

      case {a, b}
      when {IsDir, FileEntryFact},
           {FileEntryFact, IsDir},
           {IsDir, DirEntryFact},
           {DirEntryFact, IsDir}
        false
      when {FilePresent, DirAbsent},
           {DirAbsent, FilePresent}
        # E.g. (file "x") and (-dir "x") aren't contradictory.
        false
      when {FileEntryFact, FileEntryFact},
           {FileEntryFact, DirEntryFact},
           {DirEntryFact, FileEntryFact},
           {DirEntryFact, DirEntryFact}
        a.name == b.name
      else
        true
      end
    end

    # Repairs the set of facts *facts0* by removing contradictory facts, producing
    # a consensus expected state.
    private def repair(facts0 : Pf::Set(Fact)) : Pf::Set(Fact)
      facts0.transaction do |txn|
        facts0.each do |fact|
          next unless facts0.any? { |other| contradicts?(fact, other) }

          txn.delete(fact)
        end
      end
    end

    @@running = Atomic(Bool).new(false)

    private def ensure_server_running! : Nil
      return if @@running.swap(true)

      # Since PathMonitor is global we could get somebody else's paths here but then
      # they won't be present in r_demand or w_model so that's fine.
      PathMonitor.paths_finalize do |paths|
        Log.debug { "PathServer: finalize #{paths}" }

        @@r_lock.synchronize do
          @@r_demand = @@r_demand.reject(&.in?(paths))
        end

        @@w_model_lock.synchronize do
          paths.each do |path|
            @@w_model.delete(path)
          end
        end

        Log.debug { "PathServer: finalized" }
      end

      spawn(name: "PathServer read loop") { rloop }
      spawn(name: "PathServer write loop") { wloop }
      spawn(name: "PathServer monitor loop") do
        epoch = 0u64

        loop do
          epoch = PathMonitor.wait(epoch)

          @@r_world_changed.call
          @@r_waiters_signal.call
        end
      end
    end

    @@r_lock = Sync::Mutex.new
    @@r_submissions = Pf::Set(NormalPath).new
    @@r_demand = Pf::Set(NormalPath).new
    @@r_supply = Pf::Map(NormalPath, Supply).new

    @@r_world_changed = BlockingSignal.new
    @@r_waiters_signal = BlockingSignal.new

    alias Supply = Present | Absent

    defrecord Present, listing : Listing, version : UInt64
    defrecord Absent

    # We refuse to read files past this bytesize. We assume a different subsystem exists
    # for reading such files. Since we load all files into memory and talk to the file system
    # in an unpredictable manner, we can't do this for arbitrary files; only for very
    # small files.
    SAFE_FILE_BYTESIZE = 32 * 1024 * 1024 # 32 MiB

    # Read loop
    private def rloop : Nil
      Log.debug { "rloop: running" }

      epoch = 0u64

      loop do
        epoch = @@r_world_changed.wait(epoch)

        Log.trace { "rloop: woke up" }

        # Move submissions to demands. Atomically read demands and supply.
        #
        # Note that we're the only ones writing to @@r_supply. Everybody else's access
        # is read-only. On the other hand for @@r_demand, we can prune it and we can
        # read from it, that's it. More discrete modifications are not ours.
        demand, supply0 = @@r_lock.synchronize do
          @@r_demand = @@r_demand.concat(@@r_submissions)
          @@r_submissions = Pf::Set(NormalPath).new
          {@@r_demand, @@r_supply}
        end

        # Process demands.
        supply1 = Pf::Map(NormalPath, Supply).transaction do |txn|
          demand.each do |path|
            state = supply0[path]?

            case status = PathMonitor.status(path)
            in PathMonitor::Wait
              txn.assoc(path, state) if state
              next
            in PathMonitor::Absent
              txn.assoc(path, Absent.new)
              next
            in PathMonitor::Present
            end

            # If we already have an entry, and versions are the same, then nothing
            # changed in the meantime; keep the existing entry.
            if state.is_a?(Present) && status.version == state.version
              txn.assoc(path, state)
              next
            end

            begin
              # If the version number changed, request metadata from disk.
              info0 = File.info(path.unwrap)

              # If timestamps changed, proceed. If they haven't, we had some sort of
              # spurious version change which we ignore.
              if state.is_a?(Present) && state.listing.timestamp == info0.modification_time
                txn.assoc(path, state)
                next
              end

              # Otherwise, something really did change and we re-inspect the underlying
              # file system entity.
              if info0.directory?
                entries = [] of DirListingEntry

                Log.info { "inspecting directory entries at #{path}" }

                Dir.each_child(path.unwrap) do |entry|
                  entry_path = path / entry

                  begin
                    entry_info = File.info(entry_path)
                    if entry_info.file?
                      entries << FileEntry.new(NormalPath[entry_path], entry_info.modification_time)
                    elsif entry_info.directory?
                      entries << DirEntry.new(NormalPath[entry_path], entry_info.modification_time)
                    end
                  rescue e : File::Error
                    Log.trace(exception: e) { "file error while inspecting directory entry #{entry_path}" }

                    # Skip a cycle for this entry until things settle down.
                    next
                  end
                end

                listing = DirListing.new(info0.modification_time, entries)
              elsif info0.file?
                buffer = Bytes.new(8192)

                if info0.size > SAFE_FILE_BYTESIZE
                  Log.info { "computing digest for large file at #{path}" }

                  digest = File.open(path.unwrap, "rb") do |src|
                    Term::Blob::DIGEST_ALGORITHM.digest do |dst|
                      loop do
                        size = src.read(buffer)
                        break if size.zero?

                        dst.update(buffer.trim(size))
                      end
                    end
                  end

                  listing = LargeFileListing.new(info0.modification_time, digest, info0.size)
                else
                  Log.info { "reading file at #{path}" }

                  content = File.open(path.unwrap, "rb") do |src|
                    blob = Term::Blob.build do |dst|
                      loop do
                        blksize = src.read(buffer)
                        break if blksize.zero?

                        dst.write(buffer.trim(blksize))

                        if dst.bytesize > info0.size
                          raise IO::Error.new("unexpected bytesize (file is being modified in flight)")
                        end
                      end
                    end
                    Term::Blob.classify(blob)
                  end

                  # Yes, sadly, I think this is the best we can do, and even this will let stuff
                  # through sometimes (think modification time granularity 1s, we read during
                  # the second, someone writes right afterwards, we do this check, we think
                  # it wasn't modified, but it was...)
                  modified = pass do
                    info1 = File.info(path.unwrap)
                    next true unless info0.size == info1.size
                    next true unless info0.modification_time == info1.modification_time

                    false
                  end

                  if modified
                    Log.info { "file #{path} was modified in flight" }
                    next
                  end

                  listing = FileListing.new(info0.modification_time, content)
                end
              else
                next
              end

              txn.assoc(path, Present.new(listing, status.version))
            rescue e : File::Error | IO::Error | MIME::Error
              Log.trace(exception: e) { "error while inspecting #{path}" }

              # Skip a cycle for this path until things settle down.
            end
          end
        end

        next if supply0 == supply1

        # Commit new supply atomically.
        @@r_lock.synchronize do
          @@r_supply = supply1
        end

        Log.trace { "rloop: wake up waiters (supply changed)" }

        @@r_waiters_signal.call

        Log.trace { "rloop: woke up waiters (supply changed)" }
      end
    end

    @@w_supply_changed = BlockingSignal.new
    @@w_supply = Pf::Map(NormalPath, Pf::Set(Fact)).new
    @@w_supply_lock = Sync::Mutex.new

    # These @@vars are only accessed in unify() which is called exclusively
    # by wloop so they don't need any protection.
    @@w_rng = Random::PCG32.new
    @@w_model = {} of NormalPath => Bytes
    @@w_model_lock = Sync::Mutex.new

    # Write loop
    private def wloop : Nil
      Log.debug { "wloop: running" }

      epoch = 0u64

      loop do
        epoch = @@w_supply_changed.wait(epoch)

        Log.trace { "wloop: woke up" }

        # Atomically read and clear the supply.
        supply0 = @@w_supply_lock.synchronize do
          supply = @@w_supply
          @@w_supply = Pf::Map(NormalPath, Pf::Set(Fact)).new
          supply
        end

        next if supply0.empty?

        Log.trace { "wloop: process supply with #{supply0.size} entries" }

        # Repair & unify facts.
        @@w_model_lock.synchronize do
          supply0.each do |path, facts|
            facts = repair(facts)
            facts.each do |fact|
              unify(path, fact)
            end
          end
        end
      end
    end

    private def unify(path : NormalPath, fact : IsFile) : Nil
      case status = PathMonitor.status(path)
      in PathMonitor::Wait
        @@w_model.delete(path)
        return
      in PathMonitor::Absent
        @@w_model.delete(path)
      in PathMonitor::Present
        # We do not write over changes done externally because, as I "discovered",
        # they're *very* hard to distinguish from writes of our own. It's very easy
        # to get into a feedback loop if we were, say, just comparing status.version.
        # Moreover, not writing over external changes is actually useful sometimes:
        # users can modify the file externally and the program can observe it and
        # "fix" the file instead of trying to enforce the old version.
        if digest = @@w_model[path]?
          return if digest == fact.content.digest
        end
      end

      Log.debug { "wloop: begin atomic write to #{path}" }

      tmp_file = File.tempfile(@@w_rng, tempdir: path.parent.unwrap)
      tmp_path = tmp_file.path

      begin
        fact.content.read do |src|
          IO.copy(src, dst: tmp_file)
        end
        tmp_file.fsync
      ensure
        tmp_file.close
      end

      File.rename(tmp_path, path.unwrap)

      @@w_model[path] = fact.content.digest

      Log.info { "wloop: wrote to #{path}: #{fact.content.digest}" }
    rescue e : File::Error
      Log.debug(exception: e) { "wloop: error while writing to #{path}" }
    end

    private def unify(path : NormalPath, fact : IsDir) : Nil
      case PathMonitor.status(path)
      in PathMonitor::Wait
      in PathMonitor::Absent
        Log.info { "wloop: creating directory #{path}" }

        begin
          Dir.mkdir(path.unwrap)
        rescue e : File::Error
          Log.debug(exception: e) { "wloop: error while creating directory #{path}" }
        end
      in PathMonitor::Present
      end
    end

    private def unify(path : NormalPath, fact : FilePresent) : Nil
      entry_path = path / fact.name

      case PathMonitor.status(NormalPath[entry_path])
      in PathMonitor::Wait
      in PathMonitor::Absent
        Log.info { "wloop: creating file #{entry_path}" }

        begin
          File.touch(entry_path)
        rescue e : File::Error
          Log.debug(exception: e) { "wloop: error while creating file #{entry_path}" }
        end
      in PathMonitor::Present
      end
    end

    private def unify(path : NormalPath, fact : FileAbsent) : Nil
      entry_path = path / fact.name

      case PathMonitor.status(NormalPath[entry_path])
      in PathMonitor::Wait
      in PathMonitor::Absent
      in PathMonitor::Present
        Log.info { "wloop: removing file #{entry_path}" }

        begin
          File.delete(entry_path)
        rescue e : File::Error
          Log.debug(exception: e) { "wloop: error while removing file #{entry_path}" }
        end
      end
    end

    private def unify(path : NormalPath, fact : DirPresent) : Nil
      entry_path = path / fact.name

      case PathMonitor.status(NormalPath[entry_path])
      in PathMonitor::Wait
      in PathMonitor::Absent
        Log.info { "wloop: creating directory #{entry_path}" }

        begin
          Dir.mkdir(entry_path)
        rescue e : File::Error
          Log.debug(exception: e) { "wloop: error while creating directory #{entry_path}" }
        end
      in PathMonitor::Present
      end
    end

    private def unify(path : NormalPath, fact : DirAbsent) : Nil
      entry_path = path / fact.name

      case PathMonitor.status(NormalPath[entry_path])
      in PathMonitor::Wait
      in PathMonitor::Absent
      in PathMonitor::Present
        Log.info { "wloop: removing directory #{entry_path}" }

        begin
          Dir.delete(entry_path)
        rescue e : File::Error
          Log.debug(exception: e) { "wloop: error while removing directory #{entry_path}" }
        end
      end
    end

    # Indicates that the caller's request was acknowledged and is being processed
    # now. The caller should call later to get a `View`.
    defrecord Wait

    alias View = Listing | Absent

    # Returns a view of *path*. The returned view is a snapshot of the file
    # system at some unspecified point in time. The view is *eventually consistent*:
    # it may not reflect the instantaneous state of the file system.
    def view(path : NormalPath) : View | Wait
      ensure_server_running!

      @@r_lock.synchronize do
        @@r_submissions = @@r_submissions.add(path)

        case state = @@r_supply[path]?
        in Nil
        in Absent  then return state
        in Present then return state.listing
        end

        @@r_world_changed.call

        Wait.new
      end
    end

    # Blocks the current fiber until the view of some path changes, or `PathMonitor` reports
    # a change, or spuriously.
    #
    # In all cases, callers should call `view` to learn about the change or
    # resurrect paths they care about until it's too late. We assume each caller
    # knows what they're waiting for.
    #
    # For more info (esp. on *epoch*), see `PathMonitor.wait`.
    def wait(epoch : UInt64) : UInt64
      @@r_waiters_signal.wait(epoch)
    end

    # Associates a set of *facts* with *path*.
    #
    # WARNING: Just one attempt at unification is made. Whether it succeeds *eventually*
    # or not, is not guaranteed. It is certainly not guaranteed that it succeeds immediately
    # after the call.
    #
    # To ensure persistence, this operation should be executed continuously until its
    # results are independently observed. That is, if you want a guarantee that e.g.
    # a file was written to disk, the only way you can know that for sure is by inspecting
    # the contents of the disk while calling this function. That is, you need a control loop.
    # The moment you see the file you're writing appear on disk, you stop calling `converge`;
    # done. This function basically single-steps toward "convergence" of file system state
    # and the desired state described by non-contradicting *facts*. Whether this succeeds on
    # this iteration, or on the next one, or never if e.g. some malicious agent is deleting
    # the file the moment we write it, is indeterminate.
    #
    # In other words, the only way to know you've saved something on disk is to read it
    # from the disk. `PathServer` and related embrace this fully; despite the inefficiencies
    # involved (esp. in having to read and keep files in memory). We believe the trade-offs
    # are in favor in the kilobyte to megabyte file range. You are expected to use a different
    # subsystem for handling large files.
    def converge(path : NormalPath, facts facts1 : Pf::Set(Fact)) : Nil
      ensure_server_running!

      @@w_supply_lock.synchronize do
        if facts0 = @@w_supply[path]?
          facts1 += facts0
        end

        @@w_supply = @@w_supply.assoc(path, facts1)
        @@w_supply_changed.call
      end
    end

    # A shorthand for when you know all facts ahead-of-time and don't want to
    # construct the set of facts manually.
    def converge(path : NormalPath, *facts : Fact) : Nil
      converge(path, facts.map(&.as(Fact)).to_pf_set)
    end

    # Raised by high-level functions such as `read` and `write`. The polling
    # API never raises anything (unless there is an implementation error).
    class Error < Exception
    end

    # TODO: Instead of using our smart cache thingy with read(), write(), and delete(),
    # we should invert the order: the cache thingy should eventually call read(), write(),
    # and delete(). That is, instead of doing convergence loops in read() and so on, we
    # should make the convergence process call read(), write(), or delete() instead. So
    # we get the best of both worlds: callers wanting blocking behavior (including the convergence
    # process itself!) use Crystal's native File.read and friends; whereas callers wanting
    # cheap polling use view() and converge(), which are, effectively, cushions around
    # read(), write(), and delete().

    def listing(path : NormalPath) : Listing | Absent
      epoch = 0u64

      loop do
        listing = view(path)
        if listing.is_a?(Wait)
          epoch = wait(epoch)
          next
        end

        return listing
      end
    end

    # Loads the file at *path* into memory and returns its content, as a slice
    # of bytes. Raises `Error` if the file cannot be read.
    def read(path : NormalPath) : Term::Blob
      case listing = listing(path)
      in FileListing
        listing.content
      in DirListing
        raise Error.new("could not read: path is a directory: #{path}")
      in LargeFileListing
        raise Error.new("file exceeds safe file size of #{SAFE_FILE_BYTESIZE.humanize_bytes}")
      in Absent
        raise Error.new("could not read: file absent: #{path}")
      end
    end

    # Returns the content of the file at *path* as a `String`.
    #
    # Raises `Error` if the file cannot be read.
    def read_string(path : NormalPath, **kwargs) : String
      read(path, **kwargs).to_string
    end

    # Overwrites the content of the file at *path* with *content*.
    #
    # NOTE: This function may block for an indefinite amount of time, since it
    # waits for the proof that the file really was written to disk.
    def write(path : NormalPath, content : Term::Blob) : Nil
      epoch = 0u64

      loop do
        converge(path, IsFile.new(content))

        view = view(path)

        case view
        in Wait, Absent
        in FileListing
          return if content == view.content
        in DirListing
          raise Error.new("path is a directory")
        in LargeFileListing
          return if content.digest == view.digest
        end

        epoch = wait(epoch)
      end
    end

    # :ditto:
    def write(path : NormalPath, content : String, **kwargs)
      write(path, content.to_slice, **kwargs)
    end

    # Removes the file at *path*.
    #
    # Noop if the file does not exist.
    #
    # NOTE: This function may block for an indefinite amount of time, since it
    # waits for the proof that the file really was removed.
    def delete(path : NormalPath) : Nil
      loop do
        converge(path.parent, FileAbsent.new(path.basename))

        view = view(path)
        case view
        in Wait, Listing, TooLarge
          wait
        in Absent
          return # ok
        end
      end
    end

    enum Presentation
      # Present as a string if UTF-8, otherwise as a blob.
      Auto
      # Present as a blob.
      Binary
      # Present as a string even if non-UTF-8.
      Text

      def present(blob : Term::Blob)
        if text? || (auto? && blob.utf8?)
          return Term.of(String.new(blob.bytes))
        end

        blob
      end
    end

    # Converts *listing* to a term.
    def render(listing : Listing, *, presentation : Presentation = :binary) : Term
      render(listing, presentation)
    end

    # :nodoc:
    def render(listing : FileListing, presentation : Presentation) : Term
      Term.of(:file, presentation.present(listing.content), timestamp: listing.timestamp.to_s)
    end

    # :nodoc:
    def render(listing : LargeFileListing, presentation : Presentation) : Term
      Term.of(:file, timestamp: listing.timestamp.to_s, digest: listing.digest)
    end

    # :nodoc:
    def render(listing : DirListing, presentation : Presentation) : Term
      dict = Term::Dict.build do |commit|
        commit << :dir
        commit.with(:timestamp, listing.timestamp.to_s)
        commit.concat(listing.entries) { |entry| render(entry) }
      end

      Term.of(dict)
    end

    private def render(entry : FileEntry)
      Term.of(:file, entry.path, timestamp: entry.timestamp.to_s)
    end

    private def render(entry : DirEntry)
      Term.of(:dir, entry.path, timestamp: entry.timestamp.to_s)
    end

    # Parses a term *spec* into a set of facts. If *spec* itself is not recognized,
    # returns an empty set. If one of entries is not recognized, it is ignored.
    def parse(spec : Term) : Pf::Set(Fact)
      Pf::Set(Fact).transaction do |txn|
        Term.case(spec) do
          matchpi %{[file content_string]}, content: String do
            txn.add(IsFile.new(Term::Blob.new(content.to_slice)))
          end

          matchpiT %{[file content_blob]} do
            txn.add(IsFile.new(content))
          end

          matchpi %{[dir entries_*]} do
            txn.add(IsDir.new)

            entries.items.each do |entry|
              Term.case(entry) do
                matchpi %{[file name_string]}, name: String do
                  txn.add(FilePresent.new(name))
                end

                matchpi %{[dir name_string]}, name: String do
                  txn.add(DirPresent.new(name))
                end

                matchpi %{[-file name_string]}, name: String do
                  txn.add(FileAbsent.new(name))
                end

                matchpi %{[-dir name_string]}, name: String do
                  txn.add(DirAbsent.new(name))
                end

                otherwise { }
              end
            end
          end

          otherwise { }
        end
      end
    end
  end
end
