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
# - Implement the `rack.parity` node.
#
# - BUG: it doesn't seem passability works. nodes that we edit remain passable,
#   for whatever reason...
#
# At this point, most of self-hosted MuSoma should run, except for things that
# depend on path...reading/report
#
# - Add tests & write docs for `rack.alias`.
# - Add tests & write docs for `rack.parity`.
# - Add test & write docs for `rack.probe`.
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
# Remove `rack.schema` for simplicity, it isn't used anywhere and is barely tested. We can
# always add it later when we actually need it. Instead, introduce `rawjson` and `jsonp`
# formats. We should also have `xml`, `html`.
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

    # Returns the *argument vector* of this automaton. The toplevel automaton's argv
    # is obtained from command-line arguments to MxRack. Argvs of nested automata are
    # obtained by other means -- depending on how the automaton is created and stepped.
    getter argv : Term::Dict

    def initialize(@id : AutomatonId, @signal : BlockingSignal, @recognizer : Recognizer, @argv)
      @ctx = Rack::Context.new(@signal)
      @pool = Rack::RulePool.new
      @queue = Deque(WindowEvent).new
      @token = Term[Term.hashcode(Term.of(@id))]
      @repr_recognizer = ReprRecognizer.new(@token)
    end

    def has_pending_events? : Bool
      @queue.present?
    end

    # Returns `true` if this automaton is not ready for quiescence.
    def pending? : Bool
      has_pending_events? || @ctx.pending?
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
        # TODO: Should we have a way to provide argv to nested automata?
        Automaton.new(nested_id, @signal, @recognizer, argv: Term[])
      end
    end

    def enqueue(key : Term, message : Message) : Nil
      @queue << WindowEvent.new(key, message)
    end

    # Discards *all* pending events. This is typically done while the automaton is
    # paused (has no charge). Otherwise automata would behave like a "spring",
    # collecting *a lot* of events until they are unpaused (compressing the "spring"),
    # then processing them for a very long time (releasing it).
    def discard : Nil
      @queue.clear
    end

    private def reflect(ixfb : InteractionFeedback, world : Term) : Term
      root = @recognizer.recognize_world(world)
      if root.is_a?(Rack::Inert)
        return world
      end

      schedule = Rack::NodeAddrRouter::Builder(Term).new

      # Sync mouseareas with hit info.
      Rack.walk(root, Mousearea) do |mousearea, addr|
        id = NodeId.new(@id, addr)

        members = Pf::Kit.stack_array(Mousearea::MouseHit, 4)
        ixfb.hits.each do |hit|
          next unless hit.mousearea.id == id
          members << hit
        end

        node = mousearea.original.as_d

        mousearea.mice.reverse_each do |mouse|
          next if members.any? { |member| member.mouse_id == mouse.id }
          next if mouse.id.in?(ixfb.mice_captured)

          # (mousearea ... ⏏(mouse 0)⏏ ...) -> (mousearea ... ⏏ ...)
          node = node.replace(mouse.index...mouse.index + 1, Term.rep)
        end

        members.each do |member|
          next if mousearea.mice.any? { |mouse| mouse.id == member.mouse_id }

          # (mousearea ... ⏏) -> (mousearea ... ⏏(mouse 0)⏏)
          #
          # We append so as to not mess up the indices.
          node = node.append({:mouse, member.mouse_id})
        end

        unless mousearea.is_a?(Mousearea::PositionDragWithMice) || mousearea.is_a?(Mousearea::PositionAlwaysWithMice)
          schedule[addr] = Term.of(node)
          next false # do not descend (it wouldn't make sense anyway, Mousearea is not a parent)
        end

        mousearea.mice.each do |mouse|
          next unless member = members.find { |member| member.mouse_id == mouse.id }
          next unless model = node[mouse.index]?.as_d?

          if mousearea.is_a?(Mousearea::PositionDragWithMice) && !Mouse.pressed?(model)
            # Clear dl, dt when all buttons are released.
            node = Term.morph(node,
              {mouse.index, :dl, nil},
              {mouse.index, :dt, nil},
            )
            next
          end

          # Maintain dl, dt while one or more buttons are pressed on position: drag
          # mice; maintain them always on position: always mice.
          point = member.mousearea.point
          node = Term.morph(node,
            {mouse.index, :dl, point.x},
            {mouse.index, :dt, point.y},
          )
        end

        schedule[addr] = Term.of(node)

        false # do not descend
      end

      # Apply assignments.
      if assignments = ixfb.answers[@id]?
        assignments.each do |addr, bucket|
          next unless target = Rack::Hypergraph.descend?(root, addr)
          next unless original = target.original.as_d? # ?!

          result = original.transaction do |commit|
            bucket.each do |key, value|
              commit.with(key, value)
            end
          end
          schedule[addr] = Term.of(result)
        end
      end

      Rack.apply(root, schedule.router)
    end

    # Focus control.
    private def focusctl(hg : Rack::Hypergraph, waddr : Rack::NodeAddr, wnode : WindowGroup, message : Message, &submit : Rack::NodeAddr, Term ->) : Nil
      return unless message.is_a?(RunePressed)

      case message.rune
      when Term.of(:key, :tab)
        MxRack.focus_next(hg, waddr, wnode, &submit)
      when Term.of(:key, :tab, shift: true)
        MxRack.focus_prev(hg, waddr, wnode, &submit)
      when Term.of(:key, :escape)
        MxRack.focus_escape(hg, waddr, wnode, &submit)
      end
    end

    # Process variant when window spec is not known (for virtual windows created by
    # automaton...visualize).
    private def process(hg : Rack::Hypergraph, root : Rack::Root, wnode : WindowGroup, waddr : Rack::NodeAddr, message : Message) : Term
      schedule = Rack::NodeAddrRouter::Builder(Term).new
      blacklist = Set(Rack::NodeAddr).new

      focusctl(hg, waddr, wnode, message) do |addr, proposal|
        schedule[addr] = proposal
        blacklist << addr
      end

      submit = ->(addr : Rack::NodeAddr, proposal : Term) do
        return if addr.in?(blacklist)
        schedule[addr] = proposal
      end

      ctx = MxRack::HandleContext.new(hg, wnode, waddr, submit)
      MxRack.handle(ctx, message)

      Rack.apply(root, schedule.router)
    end

    # Process variant with known window spec (for OS windows created by the implicit
    # toplevel automaton).
    private def process(hg : Rack::Hypergraph, root : Rack::Root, spec : WindowSpec, wnode : WindowGroup, waddr : Rack::NodeAddr, message : Message) : Term
      schedule = Rack::NodeAddrRouter::Builder(Term).new
      blacklist = Set(Rack::NodeAddr).new

      focusctl(hg, waddr, wnode, message) do |addr, proposal|
        schedule[addr] = proposal
        blacklist << addr
      end

      submit = ->(addr : Rack::NodeAddr, proposal : Term) do
        return if addr.in?(blacklist)
        schedule[addr] = proposal
      end

      ctx = MxRack::HandleContext.new(hg, wnode, waddr, submit)
      if message.is_a?(WindowMessage)
        MxRack.handle(ctx, spec, message)
      else
        MxRack.handle(ctx, message)
      end

      Rack.apply(root, schedule.router)
    end

    # Handles one window event for the toplevel automaton (i.e., assuming real OS windows).
    #
    # NOTE: This must only be called on the toplevel automaton.
    def process(windows : Slice(GlobalWindow), ixfb : InteractionFeedback, world : Term) : Term
      assert @id.empty?

      world = reflect(ixfb, world)

      pass do
        next unless event = @queue.shift?
        next unless receiver = event.key.as_itemsonly_d?

        # Find the corresponding Window object.
        next unless window = windows.find { |candidate| candidate.key == receiver }

        # Find the corresponding WindowGroup node.
        root = @recognizer.recognize_world(world)
        next if root.is_a?(Rack::Inert)

        hg = Rack::Hypergraph.new(root)
        next unless row = WindowGroup.query?(hg, receiver.items, root) # ?!

        wnode, waddr = row
        world = process(hg, root, window.spec, wnode, waddr, event.message)
      end

      MxRack.focus_transfer(@recognizer, world)
    end

    # Handles one window event for a nested automaton (automaton...process).
    #
    # NOTE: This must only be called on a nested automaton.
    def process(world : Term, ixfb : InteractionFeedback, focus : Term?) : Term
      assert @id.present?

      world = reflect(ixfb, world)

      pass do
        next unless event = @queue.shift?

        message = event.message

        # This automaton's windows are virtual and can even be nonexistent
        # (as in, no corresponding automaton...visualize). In any case,
        # the only events we can handle are those not pertaining to windows;
        # and *focus* is used to decide which window to deliver the event to.
        # If it is unavailable, the event is dropped; window events are
        # similarly dropped.
        next unless focus = focus.as_d?
        next if message.is_a?(WindowMessage)

        root = @recognizer.recognize_world(world)
        next if root.is_a?(Rack::Inert)

        hg = Rack::Hypergraph.new(root)
        # Notice how we find the *focused* window, not the one from `event.key`. The latter
        # doesn't concern us at all here, because it refers to the toplevel OS window that
        # originally received the event.
        next unless row = WindowGroup.query?(hg, focus.items, root) # ?!

        wnode, waddr = row
        world = process(hg, root, wnode, waddr, message)
      end

      MxRack.focus_transfer(@recognizer, world)
    end

    # Returns the representation of *world* according to this automaton.
    #
    # See also: `MxRack.repr`.
    def repr(distill_cache : Visualize::DistillCache, microfold : Microfold::Codex, world : Term) : Term
      distill_ctx = Visualize::DistillContext.new(distill_cache, microfold)
      MxRack.repr(@id, @repr_recognizer, distill_ctx, @token, world)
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

  def manipulate(matchee : Term, addr : Rack::NodeAddr, backsys : Slice({Term, Term}), index : UInt32) : Term
    if index == addr.size
      return M1.backmap(backsys, matchee)
    end

    unless dict = matchee.as_d?
      return matchee
    end

    key = addr[index]
    unless value0 = dict[key]?
      return matchee
    end

    value1 = manipulate(value0, addr, backsys, index + 1)
    Term.of(dict.with(key, value1))
  end

  class Automaton
    defcase FrameContext,
      distill_cache : Visualize::DistillCache,
      microfold : Microfold::Codex,
      automata : Hash(AutomatonId, Automaton),
      windows : Slice(GlobalWindow),
      ixfb : InteractionFeedback,
      library : Term

    def self.advance(frame : FrameContext, host : Automaton) : Rack::Advance
      ->(epoch : Rack::ContextEpoch, hg : Rack::Hypergraph, txns : Array(Rack::Txn)) do
        advance(frame, host, hg, txns)
      end
    end

    def self.advance(frame : FrameContext, host : Automaton, hg : Rack::Hypergraph, txns : Array(Rack::Txn)) : Nil
      hg.each(ArgvLeaf) do |argv_leaf|
        # (argv ⏏)
        txns << Rack.txn(argv_leaf, {1, host.argv})
      end

      hg.each(AutomatonPrint) do |au|
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        guest = host.nested(frame.automata, au.node.key)

        repr = guest.repr(frame.distill_cache, frame.microfold, input.value)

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

      hg.each(AutomatonManipulate) do |au|
        next unless program = hg.occupied_place?(au.addr, au.node.program)
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        Term.matchpi?(program.value, %{(addrQ←(_*) _*)}) do
          next unless addr = Rack::NodeAddr.new?(addrQ.as_d)

          backsysQ = program.value.items.move(1)
          backsys = backsysQ.to_compact_readonly_slice do |item|
            Term.matchpi?(item, %{[backmap pattern_ backspec_]}) do
              {pattern, backspec}
            end
          end

          world0 = input.value
          world1 = MxRack.manipulate(world0, addr, backsys, index: 0u32)

          txns << Rack.txn(
            program.write(Term.rep),
            input.write(Term.rep),
            output.write(Term.rep(world1)),
          )
        end
      end

      hg.each(AutomatonStep) do |au|
        next unless input = hg.occupied_place?(au.addr, au.node.src)
        next unless output = hg.empty_place?(au.addr, au.node.dst)

        next if au.node.inhibitors.present? && au.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(au.addr, inhibitor) }

        next unless charge = hg.occupied_place?(au.addr, au.node.charge)
        next unless frame_place = hg.empty_place?(au.addr, au.node.frame)
        focus = hg.occupied_place?(au.addr, au.node.focus).try(&.value)

        guest = host.nested(frame.automata, au.node.key)

        unless charge.value == Term[:∞]
          next unless charge_amt = charge.value.as_n?

          unless charge_amt > Term[0]
            guest.discard
            next
          end
        end

        world0 = input.value
        world1 = guest.process(world0, frame.ixfb, focus)
        world2 = guest.step(frame, world1)

        world_fingerprint = Term.digest(world2)

        # Clog if there's no change.
        clog = false
        pass do
          next if guest.has_pending_events?
          next unless au.node.last_wrote? == world_fingerprint

          # NOTE: If *guest* defines some timers and similar, they will be picked
          # up by the outermost run loop, and waited for. When the wait expires,
          # the run loop will evaluate the circuit again. It will descend down here
          # and fire process() and step() on *guest*. If they manage to change the circuit,
          # this block will be skipped, and the automaton will unclog. Otherwise,
          # the automaton will remain clogged.

          clog = true
        end

        next if clog

        charge_patch = Rack.txn
        if charge_amt
          charge_patch = charge.write(Term.rep_of(charge_amt - 1))
        end

        txns << Rack.txn(
          # (automaton _ ⏏)
          Rack.txn(au, {2, world_fingerprint}),
          input.write(Term.rep),
          output.write(Term.rep(world2)),
          # TODO: write a list of subframes?
          frame_place.write(Term.rep(world0)),
          charge_patch,
        )
      end
    end
  end

  def observe(node : Rack::Node, &fn : Term ->) : Nil
    if node.is_a?(Rack::Probe)
      fn.call(node.original)
      return
    end

    case node
    in Rack::IInert, Rack::IGnd
    in Rack::Mixture, Rack::Scope, Rack::Guard
      observe(node.successor, &fn)
    in Rack::IParent
      summary = Rack.summarize(node)
      return unless summary.includes?(Rack::Probe)

      node.fanout.each do |child|
        observe(child, &fn)
      end
    end
  end

  defrecord InteractionFeedback,
    answers : Hash(AutomatonId, Hash(Rack::NodeAddr, Array({Term, Term}))),
    hits : Slice(Mousearea::MouseHit),
    mice_captured : Set(UInt64)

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
      @argv : Term::Dict,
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
      @watched = Set(Term).new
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

      ixfb = InteractionFeedback.new(visual_answers, visual_hits.to_unsafe_readonly_slice!, mice_captured)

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
        root_automaton = @automata.put_if_absent(root_id) { Automaton.new(root_id, @signal, @recognizer, @argv) }

        library = @codices.mxrack.latest.document
        @draft.set(root_automaton.process(@windows, ixfb, @draft.latest))
        frame_context = Automaton::FrameContext.new(@distill_cache, microfold, @automata, @windows, ixfb, library)
        @draft.set(root_automaton.step(frame_context, @draft.latest))
      end

      @perf.stage("Print to terminal") do
        next if @argconf.flags.quiet?
        next if @displayed == @draft.latest

        if @argconf.flags.probe?
          watching = Set(Term).new

          circuit = @recognizer.recognize_world(@draft.latest)
          MxRack.observe(circuit) do |wp|
            watching << wp
          end

          # We want to print only the probes that changed.
          (watching - @watched).each do |term|
            ML.display(@outp, term)
          end

          @watched = watching
        else
          ML.display(@outp, @draft.latest)
        end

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
