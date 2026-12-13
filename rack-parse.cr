require "./src/wirewright"
require "benchmark"
require "./src/wirewright/mxrack/event"
require "./src/wirewright/mxrack/wm"
require "./src/wirewright/mxrack/sdl_loop"
require "./src/wirewright/mxrack/textoscope"

# - Think about running assembler during repair() because, in a sense, it *is* doing repair...
# - Try running all rack tests we can, fix bugs
#     rack-future failures: 36 35 30 19 11 10 9 | 25 20 13 11 2 [preliminary] | 7 11 | 71 35 29 2 [preliminary]
#
# --- MxRack ---
#
#   - automaton
#     - how to route generic events (received by the root window) to windows/nodes
#       inside automata? how should it work? now the problem is much more cleanly
#       seen but it's still a problem
#     - implement what was reply() before on Automaton. process() should receive visual_hits
#       and so forth for each automaton, and we update things inside the automaton's
#       tree according to our automaton id.
#     - (automaton (@src @program -> (manipulate µ) -> @dst))
#     - repr widget
#     - how can we link everything up to replicate what we had in self-hosted MuSoma?
#       I think we'll have to duplicate to musoma.future.wwml and implement it there.
#
#   - ArgvLeaf
#
# - mousearea position: always should compute dl, dt (what are they?!).
#   Moreover, l: _ and t: _ are computed differently than expected, too...
#     - zoom doesn't work;
#     - panning and divider are buggy
#
# At this point, most of self-hosted MuSoma should run, except for things that
# depend on path...reading/report
#
# --- Finalize implementation of Rack ---
#
# - (med) tspace: sensor
# - (med) tspace: sensor many
# - (med) tspace: sensor queue
# - (med) tspace: sensor view
# - (med) tspace: sensor journal
# - (med) tspace: appearance
#
# - (hard) harmony: resource
# - (hard) harmony: path...reading, path...report
# - (hard) harmony: db
#
# - (boring) harmony: server
# - (boring) harmony: client
#
# --- Work on getting all Rack tests to pass ---
#
# --- Work on getting self-hosted MuSoma to run. ---
#
# --- Optimization ---
#
# - (med) use finger tree with Summary instead of children : Slice(Node) in NodeFanout
#   This should make guided traversal -- among the only things that are keeping us fast --
#   even smarter! We will likely take a hit on small circuit performance, but on very large
#   / poorly compartmentalized circuits it's a definite advantage -- basically "forced
#   optimal compartmentalization".
#
# - BUG: inputs don't see the cursor outside of text, which means selecting before first/
#   after last is impossible
#     this is more of an `?aim` problem and it's present in the "reigning" impl of MxRack too.
# - BUG(/ISSUE?): flattened slots e.g. (A x_) => ($B ^x), (B x_) => (^x) do not trigger
#   slot invalidation on change of the rule for the inner slot (here, B). This is because
#   information about the flattening is erased. We may want to preserve it or detect
#   change somehow...

module ::Ww::MxRack
  class Automaton
    defrecord WindowEvent, key : Term, message : Message

    @token : Term::Num

    def initialize(@id : AutomatonId, @signal : BlockingSignal, @recognizer : Recognizer)
      @ctx = Rack::Context.new(@signal)
      @pool = Rack::RulePool.new
      @queue = Deque(WindowEvent).new
      @token = Term[Term.hashcode(Term.of(@id))]
      @repr_recognizer = ReprRecognizer.new(@token)
    end

    # Returns `true` if this automaton is not ready for quiescence.
    def pending? : Bool
      @queue.present? || @ctx.pending?
    end

    # Returns the nearest instant to wait for, or `nil` if no such instant exists.
    def deadline? : Time::Instant?
      @ctx.deadline?
    end

    # Sweeps internal caches.
    def sweep : Nil
      @repr_recognizer.sweep
    end

    # Constructs a nested automaton at *key*, or returns the existing one.
    def nested(automata : Hash, key : Term) : Automaton
      nested_id = @id.append(key)
      automata.put_if_absent(nested_id) do
        Automaton.new(nested_id, @signal, @recognizer)
      end
    end

    def enqueue(key : Term, message : Message) : Nil
      @queue << WindowEvent.new(key, message)
    end

    private def process(
      hg : Rack::Hypergraph,
      root : Rack::Root,
      spec : WindowSpec,
      wnode : WindowGroup,
      waddr : Rack::NodeAddr,
      focused : Bool,
      message : Message,
    ) : Term
      if !focused && message.is_a?(KeyboardMessage)
        return root.original
      end

      schedule = Rack::NodeAddrRouter::Builder(Term).new
      blacklist = Set(Rack::NodeAddr).new

      # Focus control.
      pass do
        next unless press = message.as?(RunePressed)

        case press.rune
        when Term.of(:key, :tab)
          MxRack.focus_next(hg, waddr, wnode) do |addr, proposal|
            schedule[addr] = proposal
            blacklist << addr
          end
        when Term.of(:key, :tab, shift: true)
          MxRack.focus_prev(hg, waddr, wnode) do |addr, proposal|
            schedule[addr] = proposal
            blacklist << addr
          end
        when Term.of(:key, :escape)
          MxRack.focus_escape(hg, waddr, wnode) do |addr, proposal|
            schedule[addr] = proposal
            blacklist << addr
          end
        end
      end

      # Direct event message to the WindowGroup node.
      MxRack.handle(hg, spec, wnode, waddr, message) do |addr, proposal|
        next if addr.in?(blacklist)
        schedule[addr] = proposal
      end

      Rack.apply(root, schedule.router)
    end

    private def process(windows : Slice(GlobalWindow), world : Term, focused : Bool, event : WindowEvent) : Term
      Term.case(event.key) do
        matchpi %{(rxid←(_*) key←(_*))} do
          # Make sure the event is targeting a window that belongs to this automaton.
          continue unless @id.equals?(rxid.items) { |a, b| a == b }

          # Find the corresponding Window object. Windows in *windows* are identified
          # by teh full, global key.
          window = windows.find { |candidate| candidate.key == event.key }
          continue if window.nil?

          # Find the corresponding WindowGroup node.
          root = @recognizer.recognize_world(world)
          continue if root.is_a?(Rack::Inert)

          hg = Rack::Hypergraph.new(root)
          continue unless receiver = WindowGroup.query?(hg, key.items, root) # ?!

          wnode, waddr = receiver
          process(hg, root, window.spec, wnode, waddr, focused, event.message)
        end

        otherwise do
          world
        end
      end
    end

    # Processes zero or one enqueued event.
    def process(windows : Slice(GlobalWindow), world : Term, focused : Bool) : Term
      if event = @queue.shift?
        world = process(windows, world, focused, event)
      end

      # Notice how focus transfer occurs regardless of whether the automaton
      # is *focused*.
      MxRack.focus_transfer(@recognizer, world)
    end

    # Returns the representation of *world* according to this automaton.
    #
    # See also: `MxRack.repr`.
    def repr(world : Term) : Term
      MxRack.repr(@repr_recognizer, @token, world)
    end

    # Returns the windows found in this automaton.
    #
    # See also: `MxRack.windows`.
    def windows(distill_cache : Visualize::DistillCache, microfold : Microfold::Codex, world : Term) : Slice(GlobalWindow)
      root = @recognizer.recognize_world(world)
      if root.is_a?(Rack::Inert)
        return Slice(GlobalWindow).empty
      end

      root_id = NodeId.new(@id, Rack::NodeAddr.empty)
      MxRack.windows(distill_cache, microfold, root_id, root)
    end

    def step(frame : FrameContext, world : Term) : Term
      @pool, frameseq = Rack.step(@ctx, @recognizer, @pool, frame.library, world, advance: {Rack.advance, Automaton.advance(frame, self)})
      frameseq.last.world
    end
  end

  class Automaton
    defcase FrameContext,
      distill_cache : Visualize::DistillCache,
      microfold : Microfold::Codex,
      automata : Hash(AutomatonId, Automaton),
      windows : Slice(GlobalWindow),
      library : Term

    def self.advance(frame : FrameContext, host : Automaton) : Rack::Advance
      ->(epoch : Rack::ContextEpoch, hg : Rack::Hypergraph, txns : Array(Rack::Txn)) do
        advance(frame, host, hg, txns)
      end
    end

    def self.advance(frame : FrameContext, host : Automaton, hg : Rack::Hypergraph, txns : Array(Rack::Txn)) : Nil
      hg.each(AutomatonPrint) do |au|
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        guest = host.nested(frame.automata, au.node.key)

        repr = guest.repr(input.value)

        txns << Rack.txn(
          input.write(Term.rep),
          output.write(Term.rep(repr)),
        )
      end

      hg.each(AutomatonVisualize) do |au|
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        guest = host.nested(frame.automata, au.node.key)

        windows = guest.windows(frame.distill_cache, frame.microfold, input.value)
        transcript = MxRack.transcribe(windows)

        txns << Rack.txn(
          input.write(Term.rep),
          output.write(Term.rep(transcript)),
        )
      end

      hg.each(AutomatonProcess) do |au|
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        focused = false
        if focus = hg.occupied_place?(au.addr, au.node.focus)
          focused = M1.probe?(Term[], au.node.pattern, focus.value)
        end

        guest = host.nested(frame.automata, au.node.key)

        world0 = input.value
        world1 = guest.process(frame.windows, world0, focused)

        txns << Rack.txn(
          input.write(Term.rep),
          output.write(Term.rep(world1)),
        )
      end

      hg.each(AutomatonStep) do |au|
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        guest = host.nested(frame.automata, au.node.key)

        world0 = input.value
        world1 = guest.step(frame, world0)

        txns << Rack.txn(
          input.write(Term.rep),
          output.write(Term.rep(world1)),
        )
      end
    end
  end

  class Machine
    defrecord CodexDocumentSet,
      mxrack : LiveDocument,
      microfold : LiveDocument

    @microfold : Microfold::Codex?
    @displayed : Term?

    # :nodoc:
    def initialize(
      @outp : IO,
      @signal : BlockingSignal,
      @eventq : EventQueue,
      @argconf : ArgConf,
      @argv : Term,
      @mpq : MediaProgramQueue,
      @wm : WindowManager,
    )
      @perf = Perf.new("Frame 0 (seed)")
      @seed = LiveDocument.new(@argconf.seed_path, entity: "seed")
      @codices = CodexDocumentSet.new(
        mxrack: LiveDocument.new(NormalPath["runtime/codices/mxrack.codex.wwml"], entity: "MxRack codex"),
        microfold: LiveDocument.new(NormalPath["runtime/codices/ufold.codex.wwml"], entity: "Microfold codex"),
      )
      @draft = VersionedTerm.new(initial: Term.of)
      @recognizer = Recognizer.new
      @automata = {} of AutomatonId => Automaton
      @mixin_digests = Slice(Term::Str).empty # FIXME: Term::Digest
      @windows = Slice(GlobalWindow).empty
      @distill_cache = Visualize::DistillCache.new
    end

    # TODO: Automaton GC (teardown automaton & delete from @automata when it disappears from the circuit)

    def step(frameno : UInt64) : Nil
      @perf.stage("Update draft") do
        case report = @seed.latest
        in LiveDocument::Reused
          # If seed was reused, keep the current draft.
        in LiveDocument::ReusedWithWarn, LiveDocument::ReusedWithErr
          Console.display(@outp, Console::ErrLog.new(report.message.ucfirst))
        in LiveDocument::Loaded
          if merged = LiveDocument.merge3?(report.prev, @draft.latest, report.document)
            @draft.set(merged)
            Console.display(@outp, Console::NoteLog.new("Reloaded seed"))
            next
          end

          Console.display(@outp, Console::NoteLog.new("Cannot merge changes automatically, do you wish to do a full reload? [y/]"))
          next unless gets == "y"

          @draft.set(report.document)
          Console.display(@outp, Console::NoteLog.new("Fully reloaded seed"))
        end
      end

      @perf.stage("Update Microfold codex") do
        changed = false

        # Maybe the mixins changed.
        mixins = MxRack.themes(@recognizer, @codices.mxrack.latest.document, @draft.latest)
        mixin_digests = mixins.map { |mixin| Term.digest(mixin) }
        unless @mixin_digests == mixin_digests
          changed = true
          @mixin_digests = mixin_digests
        end

        # Maybe the Microfold codex changed on disk.
        case report = @codices.microfold.latest
        in LiveDocument::Reused
          # Keep the current codex.
        in LiveDocument::ReusedWithWarn, LiveDocument::ReusedWithErr
          Console.display(@outp, Console::ErrLog.new(report.message.ucfirst))
          # Keep the current codex.
        in LiveDocument::Loaded
          changed = true
        end
        base = report.document

        next unless changed

        mixins.each do |mixin|
          mixin.each_entry do |key, value|
            next unless key = key.as_itemsonly_d?
            base = Term.assign(base, key.items, to: value)
          end
        end

        # NOTE: The unwrap always succeeds but can provide diagnostics. Currently we discard
        # diagnostics but in the future we'd probably want to print them somehow.
        sync_codex = Microfold.codex(base).unwrap
        @microfold = sync_codex.to_unsafe

        if report.responds_to?(:message)
          Console.display(@outp, Console::NoteLog.new(report.message.ucfirst))
        end
      end

      @perf.stage("Broadcast latest event") do
        next unless event = @eventq.shift?

        case event
        in ResourceChanged, MousePlugged, MouseUnplugged
          @wm.broadcast(event)
        in WindowReceived
          next unless key = @wm.key?(event.session_id)
          next unless session = @wm.join?(key)

          # Let the window session handle *message*. Window sessions have a degree of
          # autonomy. For example, unless (and until) the circuit handles resizes,
          # window sessions will, by doing relayout of the currently displayed
          # window content.
          session.accept(event.message)

          # Broadcast the event to all automata.
          @automata.each_value &.enqueue(key, event.message)
        end
      end

      # FIXME: this is what we should be building in answers()!!!
      visual_answers = {} of AutomatonId => Hash(Rack::NodeAddr, Array({Term, Term}))
      visual_hits = Pf::Kit.stack_array(Mousearea::MouseHit)
      mice_captured = Set(UInt64).new

      @perf.stage("Step visuals") do
        next unless microfold = @microfold # Microfold codex must be initialized

        @perf.stage("Visualize") do
          @windows = MxRack.visualize(@distill_cache, microfold, @recognizer, @draft.latest)
        end

        @perf.stage("Submit Scenery to WM") do
          @windows.each do |window|
            session = @wm.connect(window.key)
            session.submit(window.spec, window.scenery)
          end
        end

        @perf.stage("Gather answers and hits") do
          @windows.each do |window|
            next unless session = @wm.join?(window.key)
            next unless scene = session.scene?

            answers = MxRack.answers(scene)
            answers.each do |answer|
              assignments = visual_answers.put_if_absent(answer.receiver.automaton) do
                {} of Rack::NodeAddr => Array({Term, Term})
              end
              bucket = assignments.put_if_absent(answer.receiver.addr) { [] of {Term, Term} }
              bucket << {answer.key, answer.value}
            end

            session.each_mouse_position do |mouse_id, mouse_point|
              # NOTE: We use the single-click query to get all nodes that were hit. Using
              # point query here would only get the topmost one, since point queries handle
              # occlusion. But we want to handle occlusion ourselves to support
              # `opacity: _` in mouseareas!
              hit_query = Scenery::HitQuery.new(mouse_point, mouse_point, :single)
              hit_tree = Scenery.hit(scene, hit_query)

              # This must go after assignments from *answers* because they will reset
              # ?aim, which we update (set) below for each text that was hit. This way, all
              # *un*hit texts are reset by *answers*, and then all hit texts are set below!
              text_aims = Textoscope.text_aims(scene.root.node, scene.box.translate(Scenery::Point[0, 0]), hit_tree)
              text_aims.each do |text_aim|
                next unless text_aim.is_a?(Textoscope::QualifiedTextAim)

                assignments = visual_answers.put_if_absent(text_aim.id.automaton) do
                  {} of Rack::NodeAddr => Array({Term, Term})
                end
                bucket = assignments.put_if_absent(text_aim.id.addr) { [] of {Term, Term} }
                bucket << {Term.of(:"?aim"), text_aim.description}
              end

              if session.mouse_pressed?(mouse_id)
                mice_captured << mouse_id
              end

              Mousearea.hits(hit_tree).each do |hit|
                visual_hits << Mousearea::MouseHit.new(mouse_id, hit)
              end
            end
          end
        end
      end

      # pp! visual_answers
      # pp! visual_hits

      # TODO: This is fairly slow even in noop cases, check out why? The example
      # I tried is a single $Input, it takes 500µs-1ms per frame even when just
      # moving mouse over the window. Something's wrong... It should be
      # single digit µs
      #     The culprit appears to be Rack.situate?(). It then goes to descend() and
      #     scan_scope(). To address this, we need to: speed up edge/place lookups (somehow!),
      #     and/or think about caching them, and improve NodeAddr representation so that
      #     it fits longer paths inline -- some of the cost is in NodeAddr allocation.
      @perf.stage("Step automata") do
        next unless microfold = @microfold # Microfold codex must be initialized

        root_id = AutomatonId.empty
        root_automaton = @automata.put_if_absent(root_id) { Automaton.new(root_id, @signal, @recognizer) }

        library = @codices.mxrack.latest.document
        frame_context = Automaton::FrameContext.new(@distill_cache, microfold, @automata, @windows, library)
        @draft.set(root_automaton.process(@windows, @draft.latest, focused: true))
        @draft.set(root_automaton.step(frame_context, @draft.latest))
      end

      @perf.stage("Pretty print") do
        next if @argconf.flags.quiet?
        next if @displayed == @draft.latest

        ML.display(@outp, @draft.latest)
        @displayed = @draft.latest
      end

      @perf.stage("GC") do
        @wm.gc
        @recognizer.sweep
        @automata.each_value(&.sweep)
        @microfold.try(&.sweep)
        @distill_cache.sweep
      end

      # Manage performance counters / display statistics.
      pass do
        if @argconf.flags.stat?
          perf_root = @perf.sample
          perf_root.display(@outp, depth: 0u32)
        end

        @perf.next("Frame #{frameno + 1}")
      end
    end

    def pending? : Bool
      if @microfold.nil?
        # We want to wait until the Microfold codex initializes.
        return true
      end

      if @draft.version.zero?
        # Do not break out on version=0, which is the initial draft (different from
        # the seed!). We want to wait until the seed loads, and only become quiescent
        # on the seed -- not on the initial draft!!
        return true
      end

      if @wm.has_windows?
        # Do not break out while we're showing some windows. The user may interact
        # with them any time, even if nothing is happening at the moment.
        return true
      end

      # Finally, ask the automata.
      @automata.any? { |_, automaton| automaton.pending? }
    end

    def deadline? : Time::Instant?
      nearest = nil

      @automata.each do |_, automaton|
        next unless deadline = automaton.deadline?
        nearest = nearest ? Math.min(nearest, deadline) : deadline
      end

      nearest
    end

    def run : Nil
      epoch = 0u64

      UInt64::MAX.times do |frameno|
        version0 = @draft.version
        step(frameno)
        version1 = @draft.version

        next unless version0 == version1
        # Circuit not changed.

        next unless @eventq.empty?
        # No pending events. NOTE: This doesn't appear to be racey. Is it?

        if deadline = deadline?
          now = Time.instant
          epoch = @signal.wait_until(epoch, timeout: deadline - now)
          next
        end

        # No deadlined wait so let's do an indefinite wait.
        if pending?
          epoch = @signal.wait(epoch)
          next
        end

        break
      end
    end
  end
end

MxRack.run

{% skip_file %}

# module ::Ww::MxRack
#   class Automaton
#     defrecord WindowEvent, key : Term, message : WindowMessage | MouseMessage | KeyboardMessage

#     getter token : Term::Num

#     def initialize(@id : AutomatonId, @signal : BlockingSignal, @recognizer : Recognizer)
#       @ctx = Rack::Context.new(@signal)
#       @pool = Rack::RulePool.new
#       @queue = Deque(WindowEvent).new
#       @token = Term[Term.hashcode(Term.of(@id))]
#       @repr_recognizer = ReprRecognizer.new(@token)
#     end

#     def pending? : Bool
#       @queue.present? || @ctx.pending?
#     end

#     def deadline? : Time::Instant?
#       @ctx.deadline?
#     end

#     def sweep : Nil
#       @repr_recognizer.sweep
#     end

#     def enqueue(key : Term, message : WindowMessage | MouseMessage | KeyboardMessage) : Nil
#       @queue << WindowEvent.new(key, message)
#     end

#     def process(wm : WindowManager, windows : Slice(Window), winprefix : Slice(Term), world : Term, event : WindowEvent) : Term
#       # Filter based on window prefix of the automaton.
#       return world unless winquery = event.key.as_d?
#       return world unless winquery.items.starts_with?(winprefix)

#       return world unless session = wm.join?(event.key)
#       return world unless window_scene = session.scene?

#       # Find the corresponding Window object.
#       window = windows.find { |candidate| candidate.key == winquery }
#       return world if window.nil?

#       # Find the corresponding WindowGroup node.
#       circuit = @recognizer.recognize_world(world)
#       if circuit.is_a?(Rack::Inert)
#         return world
#       end

#       hg = Rack::Hypergraph.new(circuit)
#       winsuffix = winquery.items.move(winprefix.size)
#       unless receiver = WindowGroup.query?(hg, winsuffix, circuit) # ?!
#         return world
#       end

#       window_node, window_addr = receiver

#       # window_node : WindowGroup  /  [window _*]
#       # window : Window

#       schedule = Rack::NodeAddrRouter::Builder(Term).new
#       blacklist = Set(Rack::NodeAddr).new

#       # Focus control.
#       pass do
#         next unless press = event.message.as?(RunePressed)

#         case press.rune
#         when Term.of(:key, :tab)
#           MxRack.focus_next(hg, window_addr, window_node) do |addr, proposal|
#             schedule[addr] = proposal
#             blacklist << addr
#           end
#         when Term.of(:key, :tab, shift: true)
#           MxRack.focus_prev(hg, window_addr, window_node) do |addr, proposal|
#             schedule[addr] = proposal
#             blacklist << addr
#           end
#         when Term.of(:key, :escape)
#           MxRack.focus_escape(hg, window_addr, window_node) do |addr, proposal|
#             schedule[addr] = proposal
#             blacklist << addr
#           end
#         end
#       end

#       # Direct event message to the WindowGroup node.
#       MxRack.handle(hg, window.spec, window_scene, window_node, window_addr, event.message) do |addr, proposal|
#         next if addr.in?(blacklist)
#         schedule[addr] = proposal
#       end

#       Rack.apply(circuit, schedule.router)
#     end

#     # FIXME: Event processing & focus transfer must be done fully & separately
#     # from step(), because step() can damage window specs from *windows*, on
#     # whose freshness process() relies!!!!
#     def step_turn(wm : WindowManager, windows : Slice(Window), winprefix : Slice(Term), library : Term, world : Term, focus : Bool) : Term
#       event = @queue.shift?
#       # If we're not focused, just drop the event.
#       if event && focus
#         world = process(wm, windows, winprefix, world, event)
#       end
#       world = MxRack.focus_transfer(@recognizer, world)

#       @pool, frameseq = Rack.step(@ctx, @recognizer, @pool, library, world)
#       frameseq.last.world
#     end
#   end

#   class Machine
#     defrecord CodexDocumentSet,
#       mxrack : LiveDocument,
#       microfold : LiveDocument

#     @microfold : Microfold::Codex?
#     @displayed : Term?

#     # :nodoc:
#     def initialize(
#       @outp : IO,
#       @signal : BlockingSignal,
#       @eventq : EventQueue,
#       @argconf : ArgConf,
#       @argv : Term,
#       @mpq : MediaProgramQueue,
#       @wm : WindowManager,
#     )
#       @perf = Perf.new("Frame 0 (seed)")
#       @seed = LiveDocument.new(@argconf.seed_path, entity: "seed")
#       @codices = CodexDocumentSet.new(
#         mxrack: LiveDocument.new(NormalPath["runtime/codices/mxrack.codex.wwml"], entity: "MxRack codex"),
#         microfold: LiveDocument.new(NormalPath["runtime/codices/ufold.codex.wwml"], entity: "Microfold codex"),
#       )
#       @draft = VersionedTerm.new(initial: Term.of)
#       @recognizer = Recognizer.new
#       @automata = {} of AutomatonId => Automaton
#       @mixin_digests = Slice(Term::Str).empty # FIXME: Term::Digest
#       @windows = Slice(Window).empty
#       @distill_cache = Visualize::DistillCache.new
#     end

#     private def update_draft(seed_report : LiveDocument::Reused) : Nil
#       # If seed was reused, keep the current draft.
#     end

#     private def update_draft(seed_report : LiveDocument::ReusedWithWarn) : Nil
#       Console.display(@outp, Console::ErrLog.new(seed_report.message.ucfirst))
#       # If seed was reused, keep the current draft.
#     end

#     private def update_draft(seed_report : LiveDocument::ReusedWithErr) : Nil
#       Console.display(@outp, Console::ErrLog.new(seed_report.message.ucfirst))
#       # If seed was reused, keep the current draft.
#     end

#     private def update_draft(seed_report : LiveDocument::Loaded) : Nil
#       unless merged = LiveDocument.merge3?(seed_report.prev, @draft.latest, seed_report.document)
#         Console.display(@outp, Console::NoteLog.new("Cannot merge changes automatically, do you wish to do a full reload? [y/]"))
#         if gets == "y"
#           @draft.set(seed_report.document)
#           Console.display(@outp, Console::NoteLog.new("Fully reloaded seed"))
#         end
#         return
#       end

#       @draft.set(merged)
#       Console.display(@outp, Console::NoteLog.new("Reloaded seed"))
#     end

#     # TODO: Automaton GC (teardown automaton & delete from @automata when it disappears from the circuit)

#     def step(library : Term, world : Term) : Term
#       auid = AutomatonId.empty
#       winprefix = Slice(Term).empty
#       focus = true
#       automaton = @automata.put_if_absent(auid) { Automaton.new(auid, @signal, @recognizer) }
#       automaton.step_turn(@wm, @windows, winprefix, library, world, focus)
#     end

#     # :ditto:
#     def step(library : Rack::Root, world : Rack::Inert) : Term
#       world.original
#     end

#     def reply(world : Term, &fn : Rack::Root, AutomatonId -> Term) : Term
#       circuit = @recognizer.recognize_world(world)
#       if circuit.is_a?(Rack::Inert)
#         return world
#       end

#       # There is an implicit root automaton at the toplevel. It behaves somewhat differently
#       # from `mxrack.automaton`, but it is still an automaton "at its heart".
#       fn.call(circuit, AutomatonId.empty)
#     end

#     def reply(world : Term, table, hits : Slice(MouseHit), captured) : Term
#       reply(world) do |root, automaton_id|
#         schedule = Rack::NodeAddrRouter::Builder(Term).new

#         # Sync mouseareas with hit info.
#         Rack.walk(root, Mousearea) do |mousearea, addr|
#           id = NodeId.new(automaton_id, addr)

#           members = Pf::Kit.stack_array(MouseHit, 4)
#           hits.each do |hit|
#             next unless hit.mousearea.id == id
#             members << hit
#           end

#           node = mousearea.original.as_d

#           mousearea.mice.reverse_each do |mouse|
#             next if members.any? { |member| member.mouse_id == mouse.id }
#             next if mouse.id.in?(captured)

#             # (mousearea ... ⏏(mouse 0)⏏ ...) -> (mousearea ... ⏏ ...)
#             node = node.replace(mouse.index...mouse.index + 1, Term.rep)
#           end

#           members.each do |member|
#             next if mousearea.mice.any? { |mouse| mouse.id == member.mouse_id }

#             # (mousearea ... ⏏) -> (mousearea ... ⏏(mouse 0)⏏)
#             #
#             # We append so as to not mess up the indices.
#             node = node.append({:mouse, member.mouse_id})
#           end

#           if mousearea.is_a?(Mousearea::PositionDragWithMice)
#             mousearea.mice.each do |mouse|
#               next unless member = members.find { |member| member.mouse_id == mouse.id }
#               next unless model = node[mouse.index]?.as_d?
#               next if model.includes?(:dl) && model.includes?(:dt)
#               next unless Mouse.pressed?(model)

#               point = member.mousearea.point

#               node = Term.morph(node,
#                 {mouse.index, :dl, point.x},
#                 {mouse.index, :dt, point.y},
#               )
#             end
#           end

#           schedule[addr] = Term.of(node)

#           false # do not descend (it wouldn't make sense anyway, Mousearea is not a parent)
#         end

#         # Apply assignments.
#         if assignments = table[automaton_id]?
#           assignments.each do |addr, bucket|
#             next unless target = Rack::Hypergraph.descend?(root, addr)
#             next unless original = target.original.as_d? # ?!

#             result = original.transaction do |commit|
#               bucket.each do |key, value|
#                 commit.with(key, value)
#               end
#             end
#             schedule[addr] = Term.of(result)
#           end
#         end

#         Rack.apply(root, schedule.router)
#       end
#     end

#     defrecord MouseHit, mouse_id : UInt64, mousearea : Mousearea::Hit

#     def step(frameno : UInt64) : Nil
#       @perf.stage("Update draft") do
#         update_draft(@seed.latest)
#       end

#       @perf.stage("Update Microfold codex") do
#         changed = false

#         # Maybe the mixins changed.
#         mixins = MxRack.themes(@recognizer, @codices.mxrack.latest.document, @draft.latest)
#         mixin_digests = mixins.map { |mixin| Term.digest(mixin) }
#         unless @mixin_digests == mixin_digests
#           changed = true
#           @mixin_digests = mixin_digests
#         end

#         # Maybe the Microfold codex changed on disk.
#         case report = @codices.microfold.latest
#         in LiveDocument::Reused
#           # Keep the current codex.
#         in LiveDocument::ReusedWithWarn, LiveDocument::ReusedWithErr
#           Console.display(@outp, Console::ErrLog.new(report.message.ucfirst))
#           # Keep the current codex.
#         in LiveDocument::Loaded
#           changed = true
#         end
#         base = report.document

#         next unless changed

#         mixins.each do |mixin|
#           mixin.each_entry do |key, value|
#             next unless key = key.as_itemsonly_d?
#             base = Term.assign(base, key.items, to: value)
#           end
#         end

#         # NOTE: The unwrap always succeeds but can provide diagnostics. Currently we discard
#         # diagnostics but in the future we'd probably want to print them somehow.
#         sync_codex = Microfold.codex(base).unwrap
#         @microfold = sync_codex.to_unsafe

#         if report.responds_to?(:message)
#           Console.display(@outp, Console::NoteLog.new(report.message.ucfirst))
#         end
#       end

#       @perf.stage("Broadcast latest event") do
#         next unless event = @eventq.shift?

#         case event
#         in ResourceChanged, MousePlugged, MouseUnplugged
#           @wm.broadcast(event)
#         in WindowReceived
#           next unless key = @wm.key?(event.session_id)
#           next unless session = @wm.join?(key)

#           # Let the window session handle *message*. Window sessions have a degree of
#           # autonomy. For example, unless (and until) the circuit handles resizes,
#           # window sessions will, by doing relayout of the currently displayed
#           # window content.
#           session.accept(event.message)

#           # Broadcast the event to all automata.
#           @automata.each_value &.enqueue(key, event.message)
#         end
#       end

#       @perf.stage("Step visuals") do
#         next unless microfold = @microfold # Microfold codex must be initialized

#         @perf.stage("Visualize") do
#           @windows = MxRack.visualize(@distill_cache, microfold, @recognizer, @draft.latest)
#         end

#         @perf.stage("Submit Scenery to WM") do
#           @windows.each do |window|
#             session = @wm.connect(window.key)
#             session.submit(window.spec, window.scenery)
#           end
#         end

#         # FIXME: this is what we should be building in answers()!!!
#         table = {} of AutomatonId => Hash(Rack::NodeAddr, Array({Term, Term}))
#         hits = Pf::Kit.stack_array(MouseHit)
#         captured = Set(UInt64).new

#         @perf.stage("Gather answers and hits") do
#           @windows.each do |window|
#             session = @wm.connect(window.key)
#             next unless scene = session.scene?

#             answers = MxRack.answers(scene)
#             answers.each do |answer|
#               assignments = table.put_if_absent(answer.receiver.automaton) do
#                 {} of Rack::NodeAddr => Array({Term, Term})
#               end
#               bucket = assignments.put_if_absent(answer.receiver.addr) { [] of {Term, Term} }
#               bucket << {answer.key, answer.value}
#             end

#             session.each_mouse_position do |mouse_id, mouse_point|
#               # NOTE: We use the single-click query to get all nodes that were hit. Using
#               # point query here would only get the topmost one. But we want to handle
#               # occlusion ourselves to support `opacity: _` in mouseareas!
#               hit_query = Scenery::HitQuery.new(mouse_point, mouse_point, :single)
#               hit_tree = Scenery.hit(scene, hit_query)

#               # NOTE: This must go after assignments from *answers* because they will reset
#               # ?aim, which we update (set) below for each text that was hit. This way, all
#               # *un*hit texts are reset by *answers*, and then all hit texts are set below!
#               text_aims = Textoscope.text_aims(scene.root.node, scene.box.translate(Scenery::Point[0, 0]), hit_tree)
#               text_aims.each do |text_aim|
#                 next unless text_aim.is_a?(Textoscope::QualifiedTextAim)

#                 assignments = table.put_if_absent(text_aim.id.automaton) do
#                   {} of Rack::NodeAddr => Array({Term, Term})
#                 end
#                 bucket = assignments.put_if_absent(text_aim.id.addr) { [] of {Term, Term} }
#                 bucket << {Term.of(:"?aim"), text_aim.description}
#               end

#               if session.mouse_pressed?(mouse_id)
#                 captured << mouse_id
#               end

#               Mousearea.hits(hit_tree).each do |hit|
#                 hits << MouseHit.new(mouse_id, hit)
#               end
#             end
#           end
#         end

#         @perf.stage("Broadcast answers") do
#           @draft.set(reply(@draft.latest, table, hits.to_unsafe_readonly_slice!, captured))
#         end
#       end

#       # TODO: This is fairly slow even in noop cases, check out why? The example
#       # I tried is a single $Input, it takes 500µs-1ms per frame even when just
#       # moving mouse over the window. Something's wrong... It should be
#       # single digit µs
#       #     The culprit appears to be Rack.situate?(). It then goes to descend() and
#       #     scan_scope(). To address this, we need to: speed up edge/place lookups (somehow!),
#       #     and/or think about caching them, and improve NodeAddr representation so that
#       #     it fits longer paths inline -- some of the cost is in NodeAddr allocation.
#       @perf.stage("Step automata") do
#         @draft.set(step(@codices.mxrack.latest.document, @draft.latest))
#       end

#       @perf.stage("Pretty print") do
#         next if @argconf.flags.quiet?
#         next if @displayed == @draft.latest

#         ML.display(@outp, @draft.latest)
#         @displayed = @draft.latest
#       end

#       @perf.stage("GC") do
#         @wm.gc
#         @recognizer.sweep
#         @automata.each_value(&.sweep)
#         @microfold.try(&.sweep)
#         @distill_cache.sweep
#       end

#       # Manage performance counters / display statistics.
#       pass do
#         if @argconf.flags.stat?
#           perf_root = @perf.sample
#           perf_root.display(@outp, depth: 0u32)
#         end

#         @perf.next("Frame #{frameno + 1}")
#       end
#     end

#     def pending? : Bool
#       @wm.has_windows? || @automata.any? { |_, automaton| automaton.pending? }
#     end

#     def deadline? : Time::Instant?
#       nearest = nil

#       @automata.each do |_, automaton|
#         next unless deadline = automaton.deadline?
#         nearest = nearest ? Math.min(nearest, deadline) : deadline
#       end

#       nearest
#     end

#     def run : Nil
#       epoch = 0u64

#       UInt64::MAX.times do |frameno|
#         version0 = @draft.version
#         step(frameno)
#         version1 = @draft.version

#         next unless version0 == version1
#         # Circuit not changed.

#         next unless @eventq.empty?
#         # No pending events. NOTE: This doesn't appear to be racey. Is it?

#         if deadline = deadline?
#           now = Time.instant
#           epoch = @signal.wait_until(epoch, timeout: deadline - now)
#           next
#         end

#         # No deadlined wait so let's do an indefinite wait.
#         #
#         # NOTE: Do not break out on version=0, which is the initial draft (different from
#         # the seed!). We want to wait until the seed loads, and only become quiescent
#         # on the seed -- not on the initial draft!!
#         if pending? || version1.zero?
#           epoch = @signal.wait(epoch)
#           next
#         end

#         break
#       end
#     end
#   end
# end

# MxRack.run
