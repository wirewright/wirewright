module ::Ww::Rack
  extend self

  # Represents the address of a node in a circuit.
  #
  # Node addresses are sequences of item keys to follow to reach the referenced
  # node in the circuit term.
  struct NodeAddr
    include Indexable(UInt32)

    # :nodoc:
    def initialize(@addr : Pf::UPath32)
    end

    def self.new(objects : Enumerable(T), & : T -> UInt32) : NodeAddr forall T
      objects.reduce(empty) { |addr, object| addr.append(yield object) }
    end

    def self.new?(dict : Term::Dict) : NodeAddr?
      return unless dict.itemsonly?

      new(dict.items) { |item| item.index32? || return }
    end

    def self.empty : NodeAddr
      NodeAddr.new(Pf::UPath32[])
    end

    def self.[](*keys : UInt32) : NodeAddr
      new(keys, &.itself)
    end

    def self.concat(a : NodeAddr, b : NodeAddr) : NodeAddr
      b.reduce(a) { |memo, key| memo.append(key) }
    end

    def self.concat(a : NodeAddr, offset : UInt32, b : NodeAddr) : NodeAddr
      if offset.zero?
        return concat(a, b)
      end

      b.each_with_index do |key, index|
        a = a.append(index.zero? ? offset + key : key)
      end

      a
    end

    # Lexicographical comparison of two node addresses.
    def <=>(other : NodeAddr)
      compare(other) { |key0, key1| key0 <=> key1 }
    end

    def size : Int32
      @addr.size
    end

    def unsafe_fetch(index : Int) : UInt32
      @addr[index]
    end

    def append(key : UInt32) : NodeAddr
      NodeAddr.new(@addr.append(key))
    end

    def trim(newsize : Int32) : NodeAddr
      assert newsize <= size

      newaddr = @addr
      (size - newsize).times do
        newaddr = newaddr.prior
      end

      NodeAddr.new(newaddr)
    end

    def inspect(io)
      if @addr.empty?
        io << 'ø'
        return
      end

      @addr.join(io, '—')
    end
  end

  struct NodeAddrRouter(T)
    # :nodoc:
    def initialize(
      @trie : Hash({UInt32, UInt32}, UInt32),
      @values : Array(T),
      @focus : UInt32,
    )
    end

    # :nodoc:
    SEQ_ROOT = 0u32
    # :nodoc:
    SEQ_VALUE = 1u32
    # :nodoc:
    SEQ_CHILDREN = 2u32
    # :nodoc:
    SEQ_ZERO = 3u32

    struct Builder(T)
      def initialize
        @trie = {} of {UInt32, UInt32} => UInt32
        @values = [] of T
        @seq = SEQ_ZERO
        @writable = true
      end

      def []=(addr : NodeAddr, value : T) : T
        assert @writable

        pred = SEQ_ROOT
        addr.each do |key|
          # Mark that *pred* has children
          @trie.put_if_absent({SEQ_CHILDREN, pred}, 0u32)
          pred = @trie.put_if_absent({pred, key}) do
            @seq, _ = @seq + 1, @seq
          end
        end

        value_index = @trie.put_if_absent({SEQ_VALUE, pred}, @values.size.to_u32)
        if value_index == @values.size
          @values << value
        else
          @values[value_index] = value
        end

        value
      end

      def router : NodeAddrRouter(T)
        @writable = false

        NodeAddrRouter.new(@trie, @values, focus: SEQ_ROOT)
      end
    end

    def self.build(objects : Enumerable(T), & : T -> {NodeAddr, U}) : NodeAddrRouter(U) forall T, U
      builder = Builder(U).new

      objects.each do |object|
        addr, value = yield object
        builder[addr] = value
      end

      builder.router
    end

    # Focuses the successor of the focused node after following a link with
    # the given *key*.
    def cd?(key : UInt32) : NodeAddrRouter(T)?
      return unless successor = @trie[{@focus, key}]?

      NodeAddrRouter.new(@trie, @values, focus: successor)
    end

    # Returns `true` if the focused node has one or more children (that you
    # can `cd?` into).
    def has_children? : Bool
      @trie.has_key?({SEQ_CHILDREN, @focus})
    end

    # Returns `true` if the focused node has an associated value.
    def has_value? : Bool
      @trie.has_key?({SEQ_VALUE, @focus})
    end

    # Returns the value associated with the focused node.
    def value? : T?
      return unless value_index = @trie[{SEQ_VALUE, @focus}]?

      @values[value_index]
    end
  end

  alias MergePolicy = MergeDiff | MergeSeq

  defrecord MergeDiff, depth_limit : UInt32
  defrecord MergeSeq

  class TaskBoard(Alert, Task, Result)
    Log = ::Log.for(self)

    def initialize(@wg : WaitGroup, @alert : Alert, &@fn : Task, Ping -> Result)
      @clock = Atomic(UInt64).new(1)
      @generation = 0u64
      @demand = {} of Task => UInt64
      @supply = Pf::Map(Task, Result).new
      @lock = Sync::Mutex.new
    end

    alias Ping = ->

    private class Canceled < Exception
      @callstack = CallStack.empty
    end

    private class TimedOut < Exception
      @callstack = CallStack.empty
    end

    # Returns `true` if there are pending tasks. `Alert` will be notified of
    # their completion.
    def pending? : Bool
      @lock.synchronize { @demand.present? || @supply.present? }
    end

    protected def reap : Pf::Map(Task, Result)
      @lock.synchronize do
        @supply, _ = Pf::Map(Task, Result).new, @supply
      end
    end

    protected def publish(task : Task, throttle : UInt64) : Nil
      @lock.synchronize do
        had_key = @demand.has_key?(task)

        # We update unconditionally because `#collect` depends on this to know
        # which tasks to collect.
        @demand[task] = @generation

        if had_key
          return # Deferred, already scheduled.
        end
      end

      ping = -> do
        if throttle > 0
          time = @clock.add(1, :relaxed)
          return unless time % throttle == 0
        end

        @lock.synchronize do
          unless @demand.has_key?(task)
            raise Canceled.new
          end
        end
      end

      Log.trace { "spawn task #{task.class}" }

      @wg.spawn(name: "Ww::D7::TaskBoard task") do
        result = @fn.call(task, ping)

        @lock.synchronize do
          next unless @demand.has_key?(task) # Just to be extra sure.

          @supply = @supply.assoc(task, result)
          @alert.call
        end
      rescue Canceled
      end
    end

    protected def publish?(task : Task, throttle : UInt64, deadline : Time::Span) : Result?
      started_at : Time::Instant? = nil

      # NOTE: We don't handle cancellation in the fast path since it's pure
      # overhead. Assume the calling fiber *is* the fiber that cancels.
      ping = -> do
        if throttle > 0
          time = @clock.add(1, :relaxed)
          return unless time % throttle == 0
        end

        unless start = started_at
          started_at = Time.instant
          return
        end

        now = Time.instant
        duration = now - start
        if duration >= deadline
          Log.trace { "task #{task.class} timeout duration=#{duration.total_microseconds}µs" }
          raise TimedOut.new
        end
      end

      begin
        return @fn.call(task, ping)
      rescue TimedOut
        Log.trace { "task #{task.class} timed out" }
      end

      publish(task, throttle)

      nil # Deferred
    end

    protected def cancel(tasks : Enumerable(Task)) : Nil
      @lock.synchronize do
        tasks.each do |task|
          @demand.delete(task)
        end
      end
    end

    protected def collect
      @lock.synchronize do
        @demand.select! { |_, generation| @generation == generation }
        @generation += 1
      end
    end

    # Represents a rendezvous with a task board.
    struct Access(Alert, Task, Result)
      protected def initialize(@board : TaskBoard(Alert, Task, Result), @map : Pf::Map(Task, Result))
      end

      # Returns the harvested result of *task*, if available.
      def result?(task : Task) : Result?
        @map[task]?
      end

      # Publishes or keeps alive the given *task*.
      #
      # - If *throttle* is nonzero, pings made by the function that's running
      #   the task are ignored except on every *throttle*th tick of a logical
      #   clock internal to `TaskBoard`.
      def publish(task : Task, *, throttle : UInt64 = 0u64) : Nil
        @board.publish(task, throttle)
      end

      # Publishes or keeps alive the given *task*.
      #
      # - If *throttle* is nonzero, pings made by the function that's running
      #   the task are ignored except on every *throttle*th tick of a logical
      #   clock internal to `TaskBoard`.
      # - *deadline*, triggers the execution of *task* immediately (inside the call
      #   to `publish`). If the call completes within *deadline*, its result is
      #   returned. Otherwise, the task is scheduled normally on a worker fiber.
      #
      # NOTE: *deadline* is cooperative; it can (and probably will!) be violated,
      # depending on how often the task execution function pings and on *throttle*,
      # among other things.
      def publish?(task : Task, *, throttle : UInt64 = 0u64, deadline : Time::Span) : Result?
        @board.publish?(task, throttle, deadline)
      end
    end

    # Performs rendezvous of the block with this task board: wraps a step
    # of a reactive reconciliation loop (the block).
    #
    # Harvests the results of all completed tasks, and yields a `Access` object
    # so that the block can read results of completed tasks, schedule tasks, or
    # keep pending tasks alive. After the block returns, collects canceled tasks
    # (i.e., tasks that the block did not at least "ping" to keep them alive).
    def step(&)
      begin
        yield Access.new(self, reap)
      ensure
        collect
      end
    end
  end

  # Node signatures are an optimization to speed up search for nodes of a specific
  # kind in a tree of nodes. Node signatures are essentially bitsets for class names
  # of ground (`IGnd`) and group (`IGroup`) nodes in a subtree.
  #
  # When we are searching for a node, in practice, we always know its class name.
  # Using `NodeSignature`, we can descend only into subtrees that definitely include
  # the node we're searching for.
  #
  # Instead of using e.g. a `Set` of class names, we use a bitset, to keep
  # `Summary.union` and summarization in general dirt cheap and allocation-free.
  # There is therefore the need to map node class names to node signatures.
  # This is done in the class method `.signature` of `IGnd` and `IGroup` includers.
  @[::Flags]
  enum NodeSignature : UInt128
    ScopedRule

    SigGroup
    SigProbe
    SigCellEmpty
    SigCellOccupied
    SigFeedTransfer
    SigFeedBroadcast
    SigFeedAggregate
    SigFeedDistribute
    SigFeedParallelTransfer
    SigDiscardUnconditional
    SigDiscardConditional
    SigReading
    SigTransferOne
    SigTransferMany
    SigViewOne
    SigViewOneOver
    SigViewMany
    SigViewManyOver
    SigDelay
    SigParity
    SigAlias
    SigPartBackmap
    SigPartBacksys
    SigBacksysSingle
    SigBacksysTemplate
    SigChanges
    SigFormLeaf
    SigOutletEmpty
    SigOutletOccupied
    SigFieldEmpty
    SigFieldOccupied
    SigManipulable
    SigSupervisor
    SigParserTransfer
    SigParserView
    SigRewriterTransfer
    SigRewriterView
    SigRewriterVersionedView
    SigRewriterAsymmetricVersionedView
    SigRewriterRegimeTarget
    SigRewriterRegimeTemplate
    SigFs
    SigSequencer
    SigTicker
    SigTimesource
    SigLfo
    SigPendingTimer
    SigWaitingTimer
    SigPendingCountdown
    SigWaitingCountdown
    SigClock
    SigRule
    SigSlotEmpty
    SigSlotOccupied
    SigTemplateLeaf

    SigSensorSingle
    SigSensorSingleTemplate
    SigSensorView
    SigSensorViewTemplate
    SigSensorBatch
    SigSensorBatchTemplate
    SigSensorQueue
    SigSensorQueueTemplate
    SigSensorJournal

    SigAppearanceStandalone
    SigAppearanceDependent

    SigResource
    SigPathReport
    SigPathReading

    SigDatabase

    SigNetClient
    SigNetServer

    # Unfortunately, Crystal doesn't allow us to extend Flags enums from MxRack,
    # so we have to use this...
    {% if flag?(:neomxrack) %}
      SigSite
      SigEnsemble
      SigThemeMixin
      SigWidget
      SigArgvLeaf

      SigMousePositionNever
      SigMousePositionDrag
      SigMousePositionAlways

      SigMouseareaPositionNeverWithoutMice
      SigMouseareaPositionDragWithoutMice
      SigMouseareaPositionAlwaysWithoutMice

      SigMouseareaPositionNeverWithMice
      SigMouseareaPositionDragWithMice
      SigMouseareaPositionAlwaysWithMice

      SigInputInactive
      SigInputActive
      SigInputWanted
      SigInputAlwaysActive
      SigInputAlwaysInactive
      SigInputSeized

      SigWindowGroup
      SigVisual
      SigVisualPrint

      SigAutomatonVisualize
      SigAutomatonPrint
      SigAutomatonProcess
      SigAutomatonStep
      SigAutomatonManipulate

      SigReprGnd
    {% end %}

    # NOTE: Please keep track of free slots by taking them away. This way,
    # it is easier to see how much spare space is available.

    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
    # <free>
  end

  struct TermSet64
    # :nodoc:
    def initialize(@blk : UInt64)
    end

    # Constructs an empty term set.
    def self.new : TermSet64
      new(0u64)
    end

    # :nodoc:
    def set?(bit_index : UInt64) : Bool
      (@blk & (1u64 << bit_index)) > 0
    end

    # :nodoc:
    def set(bit_index : UInt64) : TermSet64
      TermSet64.new(@blk | (1u64 << bit_index))
    end

    # Returns `true` if term set probably contains *term*.
    def probably_includes?(term : Term) : Bool
      digest = Term.hashcode(term)
      bit_index0 = (digest >> 32) % 64            # msb 32 bits -> 0-63
      bit_index1 = (digest & 0xffff_ffffu64) % 64 # lsb 32 bits -> 0-63
      set?(bit_index0) && set?(bit_index1)
    end

    # Returns the union of two term sets.
    def |(other : TermSet64) : TermSet64
      TermSet64.new(@blk | other.@blk)
    end

    # Adds *term* to term set.
    def add(term : Term) : TermSet64
      digest = Term.hashcode(term)
      bit_index0 = (digest >> 32) % 64            # msb 32 bits -> 0-63
      bit_index1 = (digest & 0xffff_ffffu64) % 64 # lsb 32 bits -> 0-63
      set(bit_index0).set(bit_index1)
    end

    def inspect(io)
      io << "TermSet64["
      @blk.to_s(io, base: 16, precision: 16)
      io << "]"
    end
  end

  struct TermSet256
    # :nodoc:
    def initialize(@blks : UInt64[4])
    end

    # Constructs an empty term set.
    def self.new : TermSet256
      new(StaticArray[0u64, 0u64, 0u64, 0u64])
    end

    # :nodoc:
    def set?(bit_index : UInt64) : Bool
      blki = bit_index & 0b11u32
      biti = bit_index >> 2
      blk = @blks[blki]
      (blk & (1u64 << biti)) > 0
    end

    # :nodoc:
    def set(bit_index : UInt64) : TermSet256
      blki = bit_index & 0b11u32
      biti = bit_index >> 2
      blks = @blks
      blks[blki] |= 1u64 << biti
      TermSet256.new(blks)
    end

    # Returns `true` if term set probably contains *term*.
    def probably_includes?(term : Term) : Bool
      digest = Term.hashcode(term)
      bit_index0 = digest & 0xffu64
      bit_index1 = (digest >> 8) & 0xffu64
      set?(bit_index0) && set?(bit_index1)
    end

    # Returns the union of two term sets.
    def |(other : TermSet256) : TermSet256
      TermSet256.new(
        StaticArray[
          @blks[0] | other.@blks[0],
          @blks[1] | other.@blks[1],
          @blks[2] | other.@blks[2],
          @blks[3] | other.@blks[3],
        ]
      )
    end

    # Adds *term* to term set.
    def add(term : Term) : TermSet256
      digest = Term.hashcode(term)
      bit_index0 = digest & 0xffu64
      bit_index1 = (digest >> 8) & 0xffu64
      set(bit_index0).set(bit_index1)
    end

    def inspect(io)
      io << "TermSet256["
      @blks.each do |blk|
        blk.to_s(io, base: 16, precision: 16)
      end
      io << "]"
    end
  end

  alias Node = IInert | IGnd | Mixture | Scope | ICircuit | IGroup | Guard

  # Represents an inert (data) node. Inert nodes are nodes not recognized by
  # Rack or its extensions.
  module IInert
    # Returns the term that this node corresponds to / is a parsed
    # representation of.
    abstract def original : Term
  end

  # Represents an inert node, such as `(p "Hello World")` or `100`.
  defrecord Inert, original : Term, includes: {IInert}

  # Ground nodes are nodes recognized by Rack or its extensions.
  module IGnd
    # Returns the term that this node corresponds to / is a parsed
    # representation of.
    abstract def original : Term

    # Returns this node's merge policy of choice.
    abstract def merge_policy : MergePolicy

    # Returns the edges that this ground node participates in.
    abstract def each_edge(& : Term ->) : Nil

    # Summaries are quite large (currently 64B). Moreover, computing them all
    # the time -- and that's pretty much what we do -- can get somewhat expensive.
    # So we cache ground node summaries. The unfortunate cost is memory and a bit
    # of synchronization.
    #
    # We can't do this in a smart constructor because we depend on each_edge,
    # which may in turn require initialization . . .
    @summary : Summary? = nil
    @summary_lock : Sync::Mutex = Sync::Mutex.new

    # :nodoc:
    #
    # WARNING: Do not call this outside of `Rack.summarize`.
    def summary : Summary
      @summary_lock.synchronize do
        @summary ||= begin
          signature = self.class.signature

          edges = TermSet256.new
          each_edge do |edge|
            edges = edges.add(edge)
          end

          Summary.with(content: signature, edges: edges)
        end
      end
    end
  end

  # A decomposition of *original* into a definition node *successor*, with a *fold*
  # function to compose possibly modified *defn* back into a possibly modified *original*.
  class Mixture
    getter original : Term
    getter successor : Node
    getter fold : Term -> Term

    def initialize(@original, @successor, @fold)
    end

    def map(& : Node -> Node) : Mixture
      Mixture.new(@original, (yield @successor), @fold)
    end
  end

  alias NodeScope = ScopeOpenExcept | ScopeClosedExcept

  defrecord ScopeOpenExcept, edges : Slice(Term)
  defrecord ScopeClosedExcept, bindings : Term::Dict

  # Wraps a *successor* node in a lexical scope qualified by *scope*.
  class Scope
    getter summary : Summary
    getter original : Term
    getter scope : NodeScope
    getter successor : IGroup

    # :nodoc:
    def initialize(@summary, @original, @scope, @successor)
    end

    def self.new(original : Term, scope : NodeScope, successor : IGroup)
      summary = Rack.summarize(successor)

      case scope
      in ScopeOpenExcept
        # We let local edges climb because there's no way we can subtract them
        # from the edge set (it's a Bloom filter-like thing).
      in ScopeClosedExcept
        # We need to translate the roster.
        edges = TermSet256.new
        scope.bindings.each_entry do |interior, exterior|
          edges = edges.add(exterior)
        end
        summary = summary.copy_with(edges: edges)
      end

      # Scopes convert unscoped rules into scoped ones.
      if summary.includes?(Rule)
        summary = summary.copy_with(
          toplevel_rule_digest: 0u64,
          content: summary.content | NodeSignature::ScopedRule,
        )
      end

      new(summary, original, scope, successor)
    end

    def map(& : Node -> Node) : Scope
      Scope.new(@original, @scope, yield @successor)
    end
  end

  # A node with zero or more children.
  module IParent
    # Returns the term that this node corresponds to / is a parsed
    # representation of.
    def original : Term
      Term.of(original_dict)
    end

    # Returns the dictionary that this node corresponds to / is a parsed
    # representation of. Notably, `children` and `range` must align with
    # this dictionary.
    abstract def original_dict : Term::Dict
    abstract def fanout : NodeFanout
    abstract def map(& : Node -> Node) : self
  end

  # A circuit or a subcircuit.
  module ICircuit
    include IParent

    abstract def leaf : Node
  end

  # A group.
  module IGroup
    include IParent
  end

  # The implementation of `rack.group`.
  defcase Group, original_dict : Term::Dict, fanout : NodeFanout, includes: {IGroup}

  class Group
    def self.signature : NodeSignature
      NodeSignature::SigGroup
    end

    def map(& : Node -> Node) : Group
      Group.new(@original_dict, @fanout.map { |child| yield child })
    end
  end

  defcase Probe, original_dict : Term::Dict, fanout : NodeFanout, includes: {IGroup}

  class Probe
    def self.signature : NodeSignature
      NodeSignature::SigProbe
    end

    def map(& : Node -> Node) : Probe
      Probe.new(@original_dict, @fanout.map { |child| yield child })
    end
  end

  module Guard
    abstract def original : Term
    abstract def successor : Node
    abstract def passable?(hg : Hypergraph, addr : NodeAddr) : Bool

    defcase Empty, original : Term, edge : Term, successor : Node, includes: {Guard} do
      @lock = Sync::Mutex.new
      @answers = {} of {Hypergraph, NodeAddr} => Bool

      def passable?(hg : Hypergraph, addr : NodeAddr) : Bool
        @lock.synchronize do
          answer = @answers[{hg, addr}]?
          unless answer.nil?
            return answer # Return "memoized" answer to break out of recursion.
          end

          @answers[{hg, addr}] = false
        end

        begin
          hg.occupied_place?(addr, edge).nil?
        ensure
          @lock.synchronize do
            @answers.delete({hg, addr})
          end
        end
      end

      def map(& : Node -> Node) : Empty
        Empty.new(@original, @edge, yield @successor)
      end
    end

    defcase Occupied, original : Term, edge : Term, pattern : M1::Op::Any, successor : Node, includes: {Guard} do
      @lock = Sync::Mutex.new
      @answers = {} of {Hypergraph, NodeAddr} => Bool

      def passable?(hg : Hypergraph, addr : NodeAddr) : Bool
        @lock.synchronize do
          answer = @answers[{hg, addr}]?
          unless answer.nil?
            return answer # Return "memoized" answer to break out of recursion.
          end

          @answers[{hg, addr}] = false
        end

        begin
          return false unless dep = hg.occupied_place?(addr, edge)
          return false unless M1.probe?(Term[], pattern, dep.value)

          true
        ensure
          @lock.synchronize do
            @answers.delete({hg, addr})
          end
        end
      end

      def map(& : Node -> Node) : Occupied
        Occupied.new(@original, @edge, @pattern, yield @successor)
      end
    end
  end

  struct NodeFanout
    include Indexable(Node)

    getter summary : Summary

    # :nodoc:
    def initialize(@summary, @children : Slice(Node), @range : Range(UInt32, UInt32))
      assert @range.exclusive?
      assert @children.size == @range.size
    end

    def self.new(children : Slice(Node), range : Range(UInt32, UInt32)) : NodeFanout
      summary = Rack.summarize(children)
      new(summary, children, range)
    end

    def size : Int
      @children.size
    end

    def unsafe_fetch(index : Int) : Node
      @children.unsafe_fetch(index)
    end

    def begin : UInt32
      @range.begin
    end

    def end : UInt32
      @range.end
    end

    def each_node_with_key(& : Node, UInt32 ->) : Nil
      @children.zip(@range) do |child, key|
        yield child, key
      end
    end

    def map(& : Node -> Node) : NodeFanout
      NodeFanout.new(@children.to_readonly_slice { |child| (yield child).as(Node) }, @range)
    end
  end

  # The implementation of `rack.cell`.
  module Cell
    include IGnd

    defcase Empty, original : Term, merge_policy : MergePolicy, edge : Term, includes: {Cell}
    defcase Occupied, original : Term, merge_policy : MergePolicy, edge : Term, value : Term, includes: {Cell}

    def Empty.signature : NodeSignature
      NodeSignature::SigCellEmpty
    end

    def Occupied.signature : NodeSignature
      NodeSignature::SigCellOccupied
    end

    def self.signature : NodeSignature
      NodeSignature::SigCellEmpty | NodeSignature::SigCellOccupied
    end

    def each_edge(& : Term ->) : Nil
      yield edge
    end
  end

  # The implementation of `rack.feed`.
  module Feed
    include IGnd

    alias Src = RefCopy | Ref
    alias Dst = RefOver | Ref

    defrecord RefCopy, ref : Ref
    defrecord RefOver, ref : Ref

    alias Ref = Edge | DictFront | DictBack

    defrecord Edge, edge : Term
    defrecord DictFront, edge : Term
    defrecord DictBack, edge : Term

    def self.src?(term : Term) : Src?
      ref_copy?(term) || ref?(term)
    end

    def self.dst?(term : Term) : Dst?
      ref_over?(term) || ref?(term)
    end

    {% for side in %w[src dst] %}
      def self.{{side.id}}_list?(term : Term) : Slice({{side.id.capitalize}})?
        return unless dict = term.as_itemsonly_d?
        return unless dict.itemsize >= 1

        members = Pf::Kit.stack_array({{side.id.capitalize}}, 4)

        dict.items.each do |item|
          return unless member = {{side.id}}?(item)
          members << member
        end

        members.to_unsafe_readonly_slice!
      end
    {% end %}

    def self.ref_copy?(term : Term) : RefCopy?
      Term.matchpi?(term, %{(copy refQ_)}) do
        return unless ref = ref?(refQ)

        RefCopy.new(ref)
      end
    end

    def self.ref_over?(term : Term) : RefOver?
      Term.matchpi?(term, %{(over refQ_)}) do
        return unless ref = ref?(refQ)

        RefOver.new(ref)
      end
    end

    def self.ref?(term : Term) : Ref?
      Term.case(term) do
        matchpi %{@_} do
          Edge.new(term)
        end

        matchpi %{(@edge_ front)} do
          DictFront.new(edge)
        end

        matchpi %{(@edge_ back)} do
          DictBack.new(edge)
        end

        otherwise { }
      end
    end

    alias Inhibitor = Edge

    def self.inhibitor?(term : Term) : Inhibitor?
      return unless Term.edge?(term)

      Edge.new(term)
    end

    def self.inhibitor_list?(terms : Enumerable(Term)) : Slice(Inhibitor)?
      inhibitors = Pf::Kit.stack_array(Inhibitor, 4)

      terms.each do |term|
        return unless inhibitor = inhibitor?(term)
        inhibitors << inhibitor
      end

      inhibitors.to_unsafe_readonly_slice!
    end

    defrecord TakeResult, value : Term, patch : (-> Txn)
    defrecord PutResult, patch : Txn

    # :nodoc:
    def self.take?(hg : Hypergraph, addr : NodeAddr, src : Edge) : TakeResult?
      return unless place = hg.occupied_place?(addr, src.edge)

      TakeResult.new(place.value, -> { place.write(Term.rep) })
    end

    # :nodoc:
    def self.take?(hg : Hypergraph, addr : NodeAddr, src : DictFront) : TakeResult?
      return unless place = hg.occupied_place?(addr, src.edge)
      return unless dict = place.value.as_d?
      return unless head = dict.items.first?

      TakeResult.new(head, -> { place.write(Term.rep_of(dict.rest)) })
    end

    # :nodoc:
    def self.take?(hg : Hypergraph, addr : NodeAddr, src : DictBack) : TakeResult?
      return unless place = hg.occupied_place?(addr, src.edge)
      return unless dict = place.value.as_d?
      return unless tail = dict.items.last?

      TakeResult.new(tail, -> { place.write(Term.rep_of(dict.prior)) })
    end

    # :nodoc:
    def self.take?(hg : Hypergraph, addr : NodeAddr, src : RefCopy) : TakeResult?
      return unless result = take?(hg, addr, src.ref)

      TakeResult.new(result.value, -> { Rack.txn })
    end

    {% if flag?(:docs) %}
      # Reads *value* at *dst*.
      def self.take?(hg : Hypergraph, addr : NodeAddr, src : Src) : TakeResult?
      end
    {% end %}

    # :nodoc:
    def self.put?(hg : Hypergraph, addr : NodeAddr, dst : Edge, value : Term) : PutResult?
      return unless place = hg.empty_place?(addr, dst.edge)

      PutResult.new(place.write(Term.rep(value)))
    end

    # :nodoc:
    def self.put?(hg : Hypergraph, addr : NodeAddr, dst : DictFront, value : Term) : PutResult?
      return unless place = hg.occupied_place?(addr, dst.edge)
      return unless dict = place.value.as_d?

      PutResult.new(place.write(Term.rep_of(dict.prepend(value))))
    end

    # :nodoc:
    def self.put?(hg : Hypergraph, addr : NodeAddr, dst : DictBack, value : Term) : PutResult?
      return unless place = hg.occupied_place?(addr, dst.edge)
      return unless dict = place.value.as_d?

      PutResult.new(place.write(Term.rep_of(dict.append(value))))
    end

    # :nodoc:
    def self.put?(hg : Hypergraph, addr : NodeAddr, dst : RefOver, value : Term) : PutResult?
      over?(hg, addr, dst.ref, value)
    end

    {% if flag?(:docs) %}
      # Writes *value* at *dst*.
      def self.put?(hg : Hypergraph, addr : NodeAddr, dst : Dst, value : Term) : PutResult?
      end
    {% end %}

    private def self.over?(hg : Hypergraph, addr : NodeAddr, dst : Edge, value : Term) : PutResult?
      return unless place = hg.place?(addr, dst.edge)

      PutResult.new(place.write(Term.rep(value)))
    end

    private def self.over?(hg : Hypergraph, addr : NodeAddr, dst : DictFront, value : Term) : PutResult?
      return unless place = hg.occupied_place?(addr, dst.edge)
      return unless dict = place.value.as_d?
      return unless dict.uitemsize > 0

      PutResult.new(place.write(Term.rep_of(dict.with(0u32, value))))
    end

    private def self.over?(hg : Hypergraph, addr : NodeAddr, dst : DictBack, value : Term) : PutResult?
      return unless place = hg.occupied_place?(addr, dst.edge)
      return unless dict = place.value.as_d?
      return unless dict.uitemsize > 0

      PutResult.new(place.write(Term.rep_of(dict.with(dict.uitemsize - 1, value))))
    end

    # Returns the edge referenced by a source or destination *object*.
    def self.edge(object : Src | Dst) : Term
      case object
      in RefCopy, RefOver
        edge(object.ref)
      in Edge, DictFront, DictBack
        object.edge
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32) # exclusive
    end

    defcase Transfer, original : Term, inhibitors : Slice(Inhibitor), src : Src, dst : Dst, includes: {Feed} do
      def self.signature : NodeSignature
        NodeSignature::SigFeedTransfer
      end

      def each_edge(& : Term ->) : Nil
        inhibitors.each { |inhibitor| yield Feed.edge(inhibitor) }
        yield Feed.edge(src)
        yield Feed.edge(dst)
      end
    end

    defcase Broadcast, original : Term, inhibitors : Slice(Inhibitor), src : Src, dsts : Slice(Dst), includes: {Feed} do
      def self.signature : NodeSignature
        NodeSignature::SigFeedBroadcast
      end

      def each_edge(& : Term ->) : Nil
        inhibitors.each { |inhibitor| yield Feed.edge(inhibitor) }
        yield Feed.edge(src)
        dsts.each { |dst| yield Feed.edge(dst) }
      end
    end

    defcase Aggregate, original : Term, inhibitors : Slice(Inhibitor), srcs : Slice(Src), dst : Dst, includes: {Feed} do
      def self.signature : NodeSignature
        NodeSignature::SigFeedAggregate
      end

      def each_edge(& : Term ->) : Nil
        inhibitors.each { |inhibitor| yield Feed.edge(inhibitor) }
        srcs.each { |src| yield Feed.edge(src) }
        yield Feed.edge(dst)
      end
    end

    defcase Distribute, original : Term, inhibitors : Slice(Inhibitor), src : Src, dsts : Slice(Dst), includes: {Feed} do
      def self.signature : NodeSignature
        NodeSignature::SigFeedDistribute
      end

      def each_edge(& : Term ->) : Nil
        inhibitors.each { |inhibitor| yield Feed.edge(inhibitor) }
        yield Feed.edge(src)
        dsts.each { |dst| yield Feed.edge(dst) }
      end
    end

    defcase ParallelTransfer, original : Term, inhibitors : Slice(Inhibitor), srcs : Slice(Src), dsts : Slice(Dst), includes: {Feed} do
      def self.signature : NodeSignature
        NodeSignature::SigFeedParallelTransfer
      end

      def each_edge(& : Term ->) : Nil
        inhibitors.each { |inhibitor| yield Feed.edge(inhibitor) }
        srcs.each { |src| yield Feed.edge(src) }
        dsts.each { |dst| yield Feed.edge(dst) }
      end
    end
  end

  module Discard
    include IGnd

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield edge
    end

    defcase Unconditional, original : Term, edge : Term, includes: {Discard} do
      def self.signature : NodeSignature
        NodeSignature::SigDiscardUnconditional
      end
    end

    defcase Conditional, original : Term, edge : Term, pattern : M1::Op::Any, includes: {Discard} do
      def self.signature : NodeSignature
        NodeSignature::SigDiscardConditional
      end
    end
  end

  # The implementation of the `rack.reading` node.
  defcase Reading, original : Term, edge : Term, includes: {IGnd} do
    def self.signature : NodeSignature
      NodeSignature::SigReading
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield edge
    end
  end

  # The implementation of the `rack.transfer` node.
  module Transfer
    include IGnd

    defcase One,
      original : Term,
      src : Term,
      dst : Term,
      pattern : M1::Op::Any,
      template : Alloy::CompiledTemplate,
      includes: {Transfer}

    class One
      def self.signature : NodeSignature
        NodeSignature::SigTransferOne
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield dst
      end
    end

    defcase Many,
      original : Term,
      inhibitors : Slice(Term),
      srcs : Slice(Term),
      dst : Term,
      pattern : M1::Op::Any,
      template : Alloy::CompiledTemplate,
      includes: {Transfer}

    class Many
      def self.signature : NodeSignature
        NodeSignature::SigTransferMany
      end

      def each_edge(& : Term ->) : Nil
        inhibitors.each { |inhibitor| yield inhibitor }
        srcs.each { |src| yield src }
        yield dst
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end
  end

  # The implementation of the `rack.view` node.
  module View
    include IGnd

    defcase One,
      original : Term,
      src : Term,
      dst : Term,
      pattern : M1::Op::Any,
      template : Alloy::CompiledTemplate,
      nop : SyncLRU(Term::Str, Bool),
      includes: {View}

    class One
      def self.signature : NodeSignature
        NodeSignature::SigViewOne
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield dst
      end
    end

    defcase OneOver,
      original : Term,
      src : Term,
      dst : Term,
      pattern : M1::Op::Any,
      template : Alloy::CompiledTemplate,
      nop : SyncLRU(Term::Str, Bool),
      includes: {View}

    class OneOver
      def self.signature : NodeSignature
        NodeSignature::SigViewOneOver
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield dst
      end
    end

    defcase Many,
      original : Term,
      srcs : Slice(Term),
      dst : Term,
      pattern : M1::Op::Any,
      template : Alloy::CompiledTemplate,
      nop : SyncLRU(Term::Str, Bool),
      includes: {Transfer}

    class Many
      def self.signature : NodeSignature
        NodeSignature::SigViewMany
      end

      def each_edge(& : Term ->) : Nil
        srcs.each { |src| yield src }
        yield dst
      end
    end

    defcase ManyOver,
      original : Term,
      srcs : Slice(Term),
      dst : Term,
      pattern : M1::Op::Any,
      template : Alloy::CompiledTemplate,
      nop : SyncLRU(Term::Str, Bool),
      includes: {Transfer}

    class ManyOver
      def self.signature : NodeSignature
        NodeSignature::SigViewManyOver
      end

      def each_edge(& : Term ->) : Nil
        srcs.each { |src| yield src }
        yield dst
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end
  end

  # Implementation of the `rack.delay` node.
  defcase Delay,
    original : Term,
    countdown : UInt32,
    successor : Term,
    includes: {IGnd}

  class Delay
    def self.signature : NodeSignature
      NodeSignature::SigDelay
    end

    def each_edge(& : Term ->) : Nil
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end
  end

  defcase Circuit, original_dict : Term::Dict, fanout : NodeFanout, leaf : Node, includes: {ICircuit}

  class Circuit
    def map(& : Node -> Node) : Circuit
      Circuit.new(@original_dict, @fanout.map { |child| yield child }, yield @leaf)
    end
  end

  defcase Device, original_dict : Term::Dict, fanout : NodeFanout, includes: {ICircuit}

  class Device
    def leaf : Node
      Inert.new(original)
    end

    def map(& : Node -> Node) : Device
      Device.new(@original_dict, @fanout.map { |child| yield child })
    end
  end

  # Representation of the `rack.parity` node.
  class Parity
    include IGnd

    getter original : Term
    getter lhs : Term
    getter rhs : Rhs
    getter template : EdgeTemplate
    getter template_dict : Term::Dict
    getter backsys : Slice({M1::Op::Any, Term::Dict})

    def initialize(@original, @lhs, @rhs, @template, @template_dict, @backsys)
    end

    def self.signature : NodeSignature
      NodeSignature::SigParity
    end

    alias Rhs = EdgeRhs | EdgeValueRhs

    defrecord EdgeRhs, edge : Term
    defrecord EdgeValueRhs, edge : Term, key : Term

    def self.rhs?(term : Term) : Rhs?
      Term.case(term) do
        matchpi %{@_} do
          EdgeRhs.new(term)
        end

        matchpi %{(@edge_ key_)} do
          EdgeValueRhs.new(edge, key)
        end

        otherwise { }
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      template.each { |member| yield member.edge }
      yield lhs
      yield rhs.edge
    end
  end

  # Representation of the `rack.alias` node.
  class Alias
    include IGnd

    getter original : Term
    getter inhibitors : Slice(Term)
    getter src : Src
    getter tgt : Term

    def initialize(@original, @inhibitors, @src, @tgt)
    end

    def self.signature : NodeSignature
      NodeSignature::SigAlias
    end

    alias Src = DirectSrc | SomeSrc

    defrecord DirectSrc, edge : Term
    defrecord SomeSrc, edge : Term

    def self.src?(term : Term) : Src?
      Term.case(term) do
        # |@ rack.alias.src
        #
        # |@pattern
        # @edge_
        #
        # |@block
        # A direct alias for *edge*. It doesn't matter whether the place at *edge*
        # is occupied or empty. All reads and writes are forwarded.
        matchpi %{@_} do
          DirectSrc.new(term)
        end

        # |@ rack.alias.src
        #
        # |@pattern
        # (some @edge_)
        #
        # |@block
        # A conditional alias for *edge*. The place at *edge* must be occupied
        # for the alias to be active. All reads and writes are forwarded.
        # If a write clears the place at *edge*, this will render the alias
        # inactive in subsequent frames.
        matchpi %{(some @edge_)} do
          SomeSrc.new(edge)
        end

        otherwise { }
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      inhibitors.each { |inhibitor| yield inhibitor }
      yield src.edge
      yield tgt
    end
  end

  module Part
    include IGnd

    # Implementation of the backmap variant of `rack.part`.
    class Backmap
      include Part

      getter original : Term
      getter src : Term
      getter dst : Term
      getter capture : Term
      getter pattern : M1::Op::Any

      defcase CacheEntry, key : Term, value : M1::EnvTraceList

      @cache = Atomic(CacheEntry?).new(nil)

      def initialize(@original, @src, @dst, @capture, @pattern)
      end

      def self.signature : NodeSignature
        NodeSignature::SigPartBackmap
      end

      # Calls `M1.matches_and_traces`, but may use / update this part node's
      # internal cache.
      def matches_and_traces(matchee : Term) : M1::EnvTraceList
        # Most mismatches don't touch shared state.
        unless M1.probably_matches?(@pattern, matchee)
          return M1::EnvTraceList.empty
        end

        # Try reading from cache.
        entry = @cache.get(:acquire)
        if entry && entry.key == matchee
          return entry.value
        end

        # Slow path.
        matches = M1.matches_and_traces(Term[], @pattern, matchee)

        entry = CacheEntry.new(matchee, matches)
        @cache.set(entry, :release)

        matches
      end
    end

    defcase Backsys,
      original : Term,
      src : Term,
      dst : Term,
      whole : Term,
      capture : Term,
      backsys : Slice({M1::Op::Any, Term::Dict}),
      includes: {Part}

    class Backsys
      def self.signature : NodeSignature
        NodeSignature::SigPartBacksys
      end
    end

    def self.signature : NodeSignature
      NodeSignature::SigPartBackmap | NodeSignature::SigPartBacksys
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield src
      yield dst
    end
  end

  module Backsys
    include IGnd

    defcase Single,
      original : Term,
      edge : Term,
      backsys : Slice({M1::Op::Any, Term::Dict}),
      nop : SyncLRU(Term::Str, Bool),
      includes: {Backsys}

    class Single
      def self.signature : NodeSignature
        NodeSignature::SigBacksysSingle
      end

      def each_edge(& : Term ->) : Nil
        yield edge
      end
    end

    defcase Template,
      original : Term,
      template : EdgeTemplate,
      template_dict : Term::Dict,
      backsys : Slice({M1::Op::Any, Term::Dict}),
      nop : SyncLRU(Term::Str, Bool),
      includes: {Backsys}

    class Template
      def self.signature : NodeSignature
        NodeSignature::SigBacksysTemplate
      end

      def each_edge(& : Term ->) : Nil
        template.each { |member| yield member.edge }
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end
  end

  defcase Changes,
    original : Term,
    edge : Term,
    maxdepth : UInt32,
    writable : Bool,
    includes: {IGnd}

  class Changes
    def self.signature : NodeSignature
      NodeSignature::SigChanges
    end

    def merge_policy : MergePolicy
      # Different parties contributing different things to the same cell with a relaxed
      # merge policy -- a cell this changes node is watching -- may require diff-based
      # merging on the `changes` node itself. Hence the need for the surface merge policy
      # on `changes`.
      MergeDiff.new(1u32)
    end

    def each_edge(& : Term ->) : Nil
      yield edge
    end

    def append(ops : Enumerable(Term)) : Term
      if op = ops.single?
        return Term.of(original.append(op))
      end

      # Sort operations to achieve deterministic ordering in the transaction.
      # The system that will interpret / execute operations will, presumably,
      # do its own sorting to properly modify the reference.
      sorted = ops.to_a.sort!
      sorted.reduce(original) { |memo, op| Term.of(memo.append(op)) }
    end

    def self.log(changes : NodeRef(Changes), before : Nil, after : Nil) : Txn
      Rack.txn # no change
    end

    def self.log(changes : NodeRef(Changes), before : Term, after : Nil) : Txn
      unless changes.node.writable
        return TxnCancel.new
      end

      op = Term.of(:drop, before)
      Rack.replace(changes, changes.node.append({op}))
    end

    def self.log(changes : NodeRef(Changes), before : Nil, after : Term) : Txn
      unless changes.node.writable
        return TxnCancel.new
      end

      op = Term.of(:put, after)
      Rack.replace(changes, changes.node.append({op}))
    end

    def self.log(changes : NodeRef(Changes), before : Term, after : Term) : Txn
      unless changes.node.writable
        return TxnCancel.new
      end

      diff = Term.diff?(before, after, depth_limit: changes.node.maxdepth)

      if diff.nil?
        op = Term.of(:set, after)
        return Rack.replace(changes, changes.node.append({op}))
      end

      insertions = {} of {Slice(Term), UInt32} => Array(Term)
      deletions = [] of Term::Diff::DeleteItem
      updates = [] of Term::Diff::WithItem | Term::Diff::PairAction

      diff.each do |action|
        case action
        in Term::Diff::InsertItem
          bucket = insertions.put_if_absent({action.prefix, action.index}) { [] of Term }
          bucket << action.item # (i.e., preserving diff-order in buckets)
        in Term::Diff::DeleteItem
          deletions << action
        in Term::Diff::WithItem, Term::Diff::PairAction
          updates << action
        end
      end

      ops = Pf::Kit.stack_array(Term)

      insertions.each do |(prefix, index), bucket|
        ops << insert_op(before, prefix, index, bucket)
      end

      deletions.each do |deletion|
        ops << delete_op(before, deletion.prefix, deletion.index, deletion.old_item)
      end

      updates.each do |update|
        case update
        in Term::Diff::WithItem
          ops << assoc_op(before, update.prefix, Term.of(update.index), update.item)
        in Term::Diff::WithPair
          ops << assoc_op(before, update.prefix, update.key, update.value)
        in Term::Diff::WithoutPair
          ops << dissoc_op(before, update.prefix, update.key, update.old_value)
        end
      end

      Rack.replace(changes, changes.node.append(ops))
    end

    private def self.insert_op(reference : Term, prefix : Slice(Term), index : UInt32, seq : Array(Term)) : Term
      Term.of(:insert, Term.of(prefix).append(index), seq)
    end

    private def self.delete_op(reference : Term, prefix : Slice(Term), index : UInt32, old_value : Term) : Term
      Term.of(:delete, Term.of(prefix).append(index), old_value)
    end

    private def self.assoc_op(reference : Term, prefix : Slice(Term), key : Term, value : Term) : Term
      Term.of(:assoc, Term.of(prefix).append(key), value)
    end

    private def self.dissoc_op(reference : Term, prefix : Slice(Term), key : Term, old_value : Term) : Term
      Term.of(:dissoc, Term.of(prefix).append(key), old_value)
    end
  end

  defrecord FormLeaf, form : Form, includes: {IGnd}

  struct FormLeaf
    def self.signature : NodeSignature
      NodeSignature::SigFormLeaf
    end

    def original : Term
      form.original
    end

    def merge_policy : MergePolicy
      form.merge_policy
    end

    def each_edge(& : Term ->) : Nil
      yield form.edge
    end
  end

  defcase Form,
    original_dict : Term::Dict,
    merge_policy : MergePolicy,
    edge : Term,
    fanout : NodeFanout,
    uniform : Bool,
    includes: {ICircuit}

  class Form
    def map(& : Node -> Node) : Form
      Form.new(@original_dict, @merge_policy, @edge, @fanout.map { |child| yield child }, @uniform)
    end

    def leaf : FormLeaf
      FormLeaf.new(self)
    end

    alias Entry = OutletEntry | FieldEntry

    defrecord OutletEntry, addr : NodeAddr, original : Term, key : Term, value : Term?, readonly : Bool
    defrecord FieldEntry, addr : NodeAddr, original : Term, key : Term, value : Term?, readonly : Bool

    private def self.scan(hg : Hypergraph, addr : NodeAddr, node : IInert, ordptr : UInt32*, fn)
    end

    private def self.scan(hg : Hypergraph, addr : NodeAddr, node : IGnd, ordptr : UInt32*, fn)
      case node
      when Outlet::Empty
        key = Term.of(ordptr.value)
        # ordptr.value += 1
        fn.call(OutletEntry.new(addr, node.original, key, nil, node.readonly?))
      when Outlet::Occupied
        key = Term.of(ordptr.value)
        ordptr.value += 1
        fn.call(OutletEntry.new(addr, node.original, key, node.value, node.readonly?))
      when Field::Empty
        fn.call(FieldEntry.new(addr, node.original, node.key, nil, node.readonly?))
      when Field::Occupied
        fn.call(FieldEntry.new(addr, node.original, node.key, node.value, node.readonly?))
      end
    end

    private def self.scan(hg : Hypergraph, addr : NodeAddr, node : Mixture | Scope, ordptr : UInt32*, fn)
      scan(hg, addr, node.successor, ordptr, fn)
    end

    private def self.scan(hg : Hypergraph, addr : NodeAddr, node : ICircuit, ordptr : UInt32*, fn)
      return if node.is_a?(Form) # Do not descend into nested forms.

      node.fanout.each_node_with_key do |child, key|
        scan(hg, addr.append(key), child, ordptr, fn)
      end
    end

    private def self.scan(hg : Hypergraph, addr : NodeAddr, node : IGroup, ordptr : UInt32*, fn)
      node.fanout.each_node_with_key do |child, key|
        scan(hg, addr.append(key), child, ordptr, fn)
      end
    end

    private def self.scan(hg : Hypergraph, addr : NodeAddr, node : Guard, ordptr : UInt32*, fn)
      return unless node.passable?(hg, addr)

      scan(hg, addr, node.successor, ordptr, fn)
    end

    def self.scan(form : ICircuit, &fn : Entry ->)
      summary = Rack.summarize(form)
      return unless summary.includes?(Outlet) || summary.includes?(Field)

      # We need this hypergraph to evaluate guards. Since forms are circuits they
      # are self-enclosed, so we're fine rooting the hypergraph at the form.
      hg = Hypergraph.new(form)

      ord = 0u32

      # Skip the form itself because we'd immediately hit the "do not descend
      # into nested forms" branch above, thinking it's a nested form.
      form.fanout.each_node_with_key do |child, key|
        scan(hg, NodeAddr[key], child, pointerof(ord), fn)
      end
    end

    def self.scan(form : ICircuit) : Slice(Form::Entry)
      entries = Pf::Kit.stack_array(Form::Entry, 8)
      Form.scan(form) do |entry|
        entries << entry
      end
      entries.to_unsafe_readonly_slice!
    end
  end

  module Outlet
    include IGnd

    def self.signature : NodeSignature
      NodeSignature::SigOutletEmpty | NodeSignature::SigOutletOccupied
    end

    def merge_policy : MergePolicy
      spec.merge_policy
    end

    def readonly? : Bool
      spec.readonly
    end

    def each_edge(& : Term ->) : Nil
      yield spec.edge
    end

    defrecord Spec,
      merge_policy : MergePolicy,
      edge : Term,
      readonly : Bool,
      copying: true

    defcase Empty, original : Term, spec : Spec, includes: {Outlet} do
      def self.signature : NodeSignature
        NodeSignature::SigOutletEmpty
      end
    end

    defcase Occupied, original : Term, spec : Spec, value : Term, includes: {Outlet} do
      def self.signature : NodeSignature
        NodeSignature::SigOutletOccupied
      end
    end

    def self.spec?(term : Term) : Spec?
      Term.case(term) do
        matchpi %{(readonly baseQ_)} do
          continue unless base = spec_base?(baseQ)

          base.copy_with(readonly: true)
        end

        otherwise { spec_base?(term) }
      end
    end

    private def self.spec_base?(term : Term) : Spec?
      Term.case(term) do
        matchpi %{(%'edge key_)} do
          Spec.new(MergeDiff.new(0u32), term, readonly: false)
        end

        matchpiT %{(policyQ_symbol edge←(%'edge key_))} do
          return unless policy = Rack.merge_policy?(policyQ)

          Spec.new(policy, edge, readonly: false)
        end

        otherwise { }
      end
    end
  end

  module Field
    include IGnd

    def self.signature : NodeSignature
      NodeSignature::SigFieldEmpty | NodeSignature::SigFieldOccupied
    end

    def merge_policy : MergePolicy
      spec.merge_policy
    end

    def key : Term
      spec.key
    end

    def readonly? : Bool
      spec.readonly
    end

    def each_edge(& : Term ->) : Nil
      yield spec.edge
    end

    defrecord Spec,
      merge_policy : MergePolicy,
      edge : Term,
      key : Term,
      readonly : Bool,
      copying: true

    defcase Empty, original : Term, spec : Spec, includes: {Field} do
      def self.signature : NodeSignature
        NodeSignature::SigFieldEmpty
      end
    end

    defcase Occupied, original : Term, spec : Spec, value : Term, includes: {Field} do
      def self.signature : NodeSignature
        NodeSignature::SigFieldOccupied
      end
    end

    def self.spec?(term : Term) : Spec?
      Term.case(term) do
        matchpi %{(readonly baseQ_)} do
          continue unless base = spec_base?(baseQ)

          base.copy_with(readonly: true)
        end

        matchpi %{(readonly baseQ_ name_)} do
          continue unless base = spec_base?(baseQ)

          base.copy_with(readonly: true, key: name)
        end

        matchpi %{(baseQ_ name_)} do
          continue unless base = spec_base?(baseQ)

          base.copy_with(key: name)
        end

        otherwise { spec_base?(term) }
      end
    end

    private def self.spec_base?(term : Term) : Spec?
      Term.case(term) do
        matchpi %{(%'edge key_)} do
          Spec.new(MergeDiff.new(0u32), term, key, readonly: false)
        end

        matchpiT %{(policyQ_symbol edge←(%'edge key_))} do
          return unless policy = Rack.merge_policy?(policyQ)

          Spec.new(policy, edge, key, readonly: false)
        end

        otherwise { }
      end
    end
  end

  defcase Manipulable,
    original : Term,
    edge : Term,
    selector : M1::Op::Any,
    env_trace_lists : M1::EnvTraceList,
    operand : Term,
    includes: {IGnd}

  class Manipulable
    def self.signature : NodeSignature
      NodeSignature::SigManipulable
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield edge
    end
  end

  defcase Supervisor,
    original : Term,
    tasks : Term,
    reference_edge : Term,
    task_edge : Term,
    keyp : M1::Op::Any,
    pool : Pool,
    template : Term::Dict,
    includes: {IGnd}

  class Supervisor
    def self.signature : NodeSignature
      NodeSignature::SigSupervisor
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield tasks
      yield pool.edge
    end

    alias Pool = DevicePool | ModulePool

    defrecord DevicePool, edge : Term
    defrecord ModulePool, edge : Term, bindings : Term::Dict

    defrecord Fixture, original : Term

    defrecord Task, key : Term, body : Term, copying: true

    defrecord Worker,
      original : Term,
      key : Term,
      reference : Term,
      current : Term?,
      reference_index : UInt32,
      current_index : UInt32,
      copying: true

    # Instantiates a worker for *task*.
    def self.worker(supervisor : Supervisor, task : Task) : Worker
      original = Term::Dict.build do |commit|
        case pool = supervisor.pool
        in DevicePool
          commit << :device
        in ModulePool
          commit << :module
          commit << pool.bindings
        end

        commit << {:cell, {:edge, :reference}, task.body}
        commit << {:cell, supervisor.task_edge, task.body}
        commit.concat(supervisor.template.items)
      end

      reference = current = task.body
      case supervisor.pool
      in DevicePool
        reference_index = 1u32 # < refer to the dict we've just constructed
        current_index = 2u32   # <
      in ModulePool
        reference_index = 2u32
        current_index = 3u32
      end
      Worker.new(Term.of(original), task.key, reference, current, reference_index, current_index)
    end

    # Returns the value of a cell at *edge* in a *worker*.
    def self.worker_get?(ahead : Term::Dict::ItemsView, edge : Term) : {Term?, UInt32}?
      ahead.zip(ahead.b...ahead.e) do |child, index|
        Term.case(child) do
          matchpi %{[cell @candidate_ value_]} do
            next unless candidate == edge
            return value, index.to_u32
          end

          matchpi %{[cell @candidate_]} do
            return nil, index.to_u32
          end

          otherwise { }
        end
      end
    end

    # Parses a task dict into a sequence of `Task`s and `Fixture`s (unrecognized terms
    # which `supervisor` leaves as-is).
    def self.task_seq(supervisor : Supervisor, tasks : Term::Dict) : Array(Task | Fixture)
      seq = [] of Task | Fixture

      tasks.items.each do |item|
        added = false

        pass do
          next unless env = M1.match?(Term[], supervisor.keyp, item)
          next unless entry = env.ee.first?
          _, key = entry

          seq << Task.new(key, item)
          added = true
        end

        next if added

        seq << Fixture.new(item)
      end

      seq
    end

    # :nodoc:
    SYM_DEVICE = Term.of(:device)
    # :nodoc:
    SYM_MODULE = Term.of(:module)

    # Parses a worker pool dict into a sequence of `Worker`s and `Fixture`s (unrecognized
    # terms which `supervisor` leaves as-is).
    def self.worker_seq(supervisor : Supervisor, workers : Term::Dict) : Array(Worker | Fixture)
      seq = [] of Worker | Fixture

      workers.items.each do |item|
        added = false

        pass do
          next unless worker = item.as_d?
          next unless worker.itemsize >= 2

          ahead = worker.items

          case pool = supervisor.pool
          in Supervisor::DevicePool
            next unless ahead.starts_with?({SYM_DEVICE})
            ahead = ahead.move(1)
          in Supervisor::ModulePool
            next unless ahead.starts_with?({SYM_MODULE, pool.bindings})
            ahead = ahead.move(2)
          end

          next unless row = worker_get?(ahead, supervisor.reference_edge)

          reference, reference_index = row
          next if reference.nil?
          next unless env = M1.match?(Term[], supervisor.keyp, reference)
          next unless entry = env.ee.first?
          _, key = entry

          next unless row = worker_get?(ahead, supervisor.task_edge)
          current, current_index = row

          seq << Worker.new(item, key, reference, current, reference_index, current_index)
          added = true
        end

        next if added

        seq << Fixture.new(item)
      end

      seq
    end

    alias TaskMap = Hash(Term, Array(Task))
    alias WorkerMap = Hash(Term, Array(Worker))

    # Indexes a sequence of workers and fixtures *seq*.
    def self.worker_map(seq : Array(Worker | Fixture)) : WorkerMap
      map = WorkerMap.new

      seq.each do |item|
        case item
        in Fixture
        in Worker
          bucket = map.put_if_absent(item.key) { [] of Worker }
          bucket << item
        end
      end

      map
    end

    # Creates a task order map, which maps a task key to the index of
    # the corresponding task.
    def self.task_order(seq : Array(Task | Fixture)) : Hash(Term, UInt32)
      seq.each
        .select(Task)
        .with_index
        .to_h { |task, index| {task.key, index.to_u32} }
    end

    # Indexes a sequence of tasks and fixtures *seq*.
    def self.task_map(seq : Array(Task | Fixture)) : TaskMap
      map = TaskMap.new

      seq.each do |item|
        case item
        in Fixture
        in Task
          bucket = map.put_if_absent(item.key) { [] of Task }
          bucket << item
        end
      end

      map
    end

    # *delete* is a set of keys. Tasks with these keys must be removed.
    # *update* maps a key to the corresponding updated task.
    defrecord TaskPlan,
      delete = Set(Term).new,
      update = {} of Term => Term

    struct TaskPlan
      def empty? : Bool
        delete.empty? && update.empty?
      end
    end

    # *create* is a list of tasks for which workers should be inserted.
    # *update* maps a key to a task. Workers must update their reference and
    # current cell to the task.
    # *delete* is a set of keys. Workers with these keys must be removed.
    defrecord WorkerPlan,
      create = Array(Task).new,
      update = {} of Term => Term,
      delete = Set(Term).new

    struct WorkerPlan
      def empty? : Bool
        create.empty? && update.empty? && delete.empty?
      end
    end

    def self.plan(task_map : TaskMap, worker_map : WorkerMap) : {TaskPlan, WorkerPlan}
      task_plan = TaskPlan.new
      worker_plan = WorkerPlan.new

      task_map.each do |key, bucket|
        # Prune devices for colliding tasks.
        unless task = bucket.single?
          worker_plan.delete << key
          next
        end

        unless associated_workers = worker_map[key]?
          worker_plan.create << task
          next
        end

        # If there are two or more workers on the same key, delete them.
        # They collide.
        unless worker = associated_workers.single?
          worker_plan.delete << key # this will delete all of them
          next
        end

        # Process changes of tasks by workers.
        current = worker.current

        if current.nil?
          # The worker wants to remove itself and the associated task. Perhaps
          # the task is "complete".
          task_plan.delete << key
          worker_plan.delete << key
          next
        end

        # NOTE: The order of conditions matters here: we want task change to win
        # if both worker's own copy of task and the corresponding task in
        # tasks change.

        # The task in tasks changed. Update the worker's copy.
        unless worker.reference == task.body
          worker_plan.update[key] = task.body
          next
        end

        # The worker's own copy of task changed. Update the task and the worker's
        # reference copy.
        unless worker.reference == current
          task_plan.update[key] = current
          worker_plan.update[key] = current
          next
        end
      end

      # Prune workers without associated tasks.
      worker_map.each do |key, bucket|
        next if task_map.has_key?(key)

        worker_plan.delete << key
      end

      {task_plan, worker_plan}
    end

    def self.execute(supervisor : Supervisor, seq : Array(Task | Fixture), plan : TaskPlan) : Array(Task | Fixture)
      seq.compact_map do |item|
        case item
        in Fixture
          item # Keep it as-is.
        in Task
          next if item.key.in?(plan.delete) # Skip it if they want to delete it.

          updated = plan.update[item.key]?
          updated ? item.copy_with(body: updated) : item
        end
      end
    end

    def self.execute(supervisor : Supervisor, seq : Array(Worker | Fixture), plan : WorkerPlan) : Array(Worker | Fixture)
      seq = seq.compact_map do |item|
        case item
        in Fixture
          item
        in Worker
          next if item.key.in?(plan.delete) # Skip it if they want to delete it.

          updated = plan.update[item.key]?
          updated ? item.copy_with(reference: updated, current: updated) : item
        end
      end

      plan.create.each do |task|
        seq << worker(supervisor, task)
      end

      seq
    end

    def self.render(seq : Array(Task | Fixture), tasks : Term::Dict) : Term::Dict
      Term::Dict.build do |commit|
        seq.each do |item|
          case item
          in Fixture then commit << item.original
          in Task    then commit << item.body
          end
        end
      end
    end

    def self.render(seq : Array(Worker | Fixture), order : Hash(Term, UInt32), workers : Term::Dict) : Term::Dict
      # Sort workers so that they have the same order as their corresponding tasks.
      workerq = seq.select(Worker)
      workerq.sort_by! { |worker| order[worker.key] }

      # Render the resulting pool.
      Term::Dict.build do |commit|
        seq.each do |item|
          case item
          in Fixture
            commit << item.original
          in Worker
            item = workerq.shift # shadow

            # 2 refers to the cell's value:
            #   (cell @reference ⏏)
            #   (cell @current ⏏)
            commit << Term.morph(item.original,
              {item.reference_index, 2, item.reference},
              {item.current_index, 2, item.current},
            )
          end
        end
      end
    end

    def self.ordered?(seq : Array(Worker | Fixture), order : Hash(Term, UInt32)) : Bool
      seq.each
        .select(Worker)
        .map { |worker| order[worker.key] }
        .cons_pair
        .all? { |l, r| l < r }
    end

    @@nops = SyncLRU(Term::Str, Bool).new(capacity: 128)

    def self.repair(hg : Hypergraph, txns : Array(Txn), supervisor : NodeRef(Supervisor)) : Nil
      # Fetch stuff from the hypergraph.
      if tasks_cell = hg.occupied_place?(supervisor.addr, supervisor.node.tasks)
        tasks0 = tasks_cell.value.as_d?
      end
      tasks0 ||= Term[]

      return unless pool_cell = hg.place?(supervisor.addr, supervisor.node.pool.edge)

      workers0 = pool_cell.as?(Place::Occupied).try(&.value.as_d?) || Term[]

      digest = Term.digest(supervisor.node.original, workers0, tasks0)
      return if !!@@nops.get?(digest) # Fast path if we've recently learned it's a nop.

      # Parse tasks.
      task_seq = Supervisor.task_seq(supervisor.node, tasks0)
      task_order = Supervisor.task_order(task_seq)
      task_map = Supervisor.task_map(task_seq)

      # Parse workers.
      worker_seq = Supervisor.worker_seq(supervisor.node, workers0)
      worker_map = Supervisor.worker_map(worker_seq)

      # Build and execute plans.
      task_plan, worker_plan = Supervisor.plan(task_map, worker_map)

      unless task_plan.empty?
        task_seq = Supervisor.execute(supervisor.node, task_seq, task_plan)
      end
      unless worker_plan.empty?
        worker_seq = Supervisor.execute(supervisor.node, worker_seq, worker_plan)
      end

      # Render the new task and worker dicts.

      # Task render() only depends on the task plan.
      unless task_plan.empty?
        tasks1 = Supervisor.render(task_seq, tasks0)
      end

      # Worker render() can be skipped if the worker plan is empty, and also
      # if the order of workers is proper -- if it is not, render() may want
      # to sort them.
      unless worker_plan.empty? && Supervisor.ordered?(worker_seq, task_order)
        workers1 = Supervisor.render(worker_seq, task_order, workers0)
      end

      # Produce transactions.

      if workers1 && workers0 != workers1
        pool_patch = pool_cell.write(Term.rep_of(workers1))
      end

      if tasks1 && tasks_cell && tasks0 != tasks1
        tasks_patch = tasks_cell.write(Term.rep_of(tasks1))
      end

      if pool_patch.nil? && tasks_patch.nil?
        @@nops.put(digest, true) # Remember it's a nop to avoid wasting time in the future.
        return
      end

      txns << Rack.txn(tasks_patch || Rack.txn, pool_patch || Rack.txn)
    end
  end

  module Parser
    include IGnd

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield src
      yield dst
    end

    defcase Transfer,
      original : Term,
      src : Term,
      dst : Term,
      error : Term?,
      grammar : ParseKit::GrammarF,
      grammar_digest : Term::Str,
      top : Term::Sym,
      cache : SyncLRU(Term::Str, Result),
      includes: {Parser}

    class Transfer
      def self.signature : NodeSignature
        NodeSignature::SigParserTransfer
      end
    end

    defcase View,
      original : Term,
      src : Term,
      dst : Term,
      error : Term?,
      grammar : ParseKit::GrammarF,
      grammar_digest : Term::Str,
      top : Term::Sym,
      cache : SyncLRU(Term::Str, Result),
      includes: {Parser}

    class View
      def self.signature : NodeSignature
        NodeSignature::SigParserView
      end
    end

    defrecord Task,
      text : Term::Str,
      grammar : ParseKit::GrammarF,
      grammar_digest : Term::Str,
      top : Term::Sym

    struct Task
      def_equals_and_hash text, grammar_digest, top
    end

    alias Result = Term | ParseKit::Err

    def self.execute(task : Task, ping) : Result
      seln = task.text.to(Pf::StringSeln)
      ctx = ParseKit.context(task.grammar, ping)
      ParseKit.resolve(ParseKit.parse(ctx, task.top, seln))
    end
  end

  module Rewriter
    include IGnd

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    defcase Transfer,
      original : Term,
      src : Term,
      dst : Term,
      rho : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      includes: {Rewriter}

    class Transfer
      def self.signature : NodeSignature
        NodeSignature::SigRewriterTransfer
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield dst
      end
    end

    defcase View,
      original : Term,
      src : Term,
      dst : Term,
      rho : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      includes: {Rewriter}

    class View
      def self.signature : NodeSignature
        NodeSignature::SigRewriterView
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield dst
      end
    end

    defcase VersionedView,
      original : Term,
      src : Term,
      version : Term,
      dst : Term,
      rho : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      includes: {Rewriter}

    class VersionedView
      def self.signature : NodeSignature
        NodeSignature::SigRewriterVersionedView
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield version
        yield dst
      end
    end

    defcase AsymmetricVersionedView,
      original : Term,
      src : Term,
      version : Term,
      dst : Term,
      rho : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      includes: {Rewriter}

    class AsymmetricVersionedView
      def self.signature : NodeSignature
        NodeSignature::SigRewriterAsymmetricVersionedView
      end

      def each_edge(& : Term ->) : Nil
        yield src
        yield version
        yield dst
      end
    end

    defcase RegimeTarget,
      original : Term,
      target : Term,
      rho : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      nop : SyncLRU(Term::Str, Bool),
      includes: {Rewriter}

    class RegimeTarget
      def self.signature : NodeSignature
        NodeSignature::SigRewriterRegimeTarget
      end

      def each_edge(& : Term ->) : Nil
        yield target
      end
    end

    defcase RegimeTemplate,
      original : Term,
      template : EdgeTemplate,
      template_dict : Term::Dict,
      rho : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      nop : SyncLRU(Term::Str, Bool),
      includes: {Rewriter}

    class RegimeTemplate
      def self.signature : NodeSignature
        NodeSignature::SigRewriterRegimeTemplate
      end

      def each_edge(& : Term ->) : Nil
        template.each { |member| yield member.edge }
      end
    end

    defrecord Task,
      rewriter : Rho::Rewriter,
      cache : Rho::IRewriteCache,
      input : Term

    alias Result = Term

    def self.execute(task : Task, ping) : Result
      Rho.rewrite(task.rewriter, task.input, cache: task.cache, ping: ping)
    end

    def self.rewriter_and_cache(spec : Term, data : Term) : {Rho::Rewriter, Rho::IRewriteCache}
      Term.case(spec) do
        matchpiT %{(cached rwspec_ ⍊ capacity: (%optional 32 capacity←(%number +i32)))} do
          rewriter = Rho.rewriter!(rwspec, data)
          cache = SyncLRU({Rho::RewriterId, Term}, Term::Rep).new(capacity)
          {rewriter, cache}
        end

        otherwise do
          rewriter = Rho.rewriter!(spec, data)
          cache = Uncached({Rho::RewriterId, Term}, Term::Rep).new
          {rewriter, cache}
        end
      end
    end
  end

  defcase Fs,
    original : Term,
    command : Term,
    response : Term,
    includes: {IGnd}

  class Fs
    def self.signature : NodeSignature
      NodeSignature::SigFs
    end

    module Submission
      alias Any = None | Some

      defrecord None, fs : NodeRef(Fs)
      defrecord Some, fs : NodeRef(Fs), command : Place::Occupied, response : Place::Empty
    end

    def self.advance(epoch : ContextEpoch, hg : Hypergraph, txns : Array(Txn)) : Nil
      overview = {} of Worldboard::FsMachine => Array(Submission::Any)
      overview.compare_by_identity

      hg.each(Fs) do |fs|
        machine = epoch.worldboard.single?(Worldboard::FsMachine)
        machine ||= epoch.worldboard.spawn(Worldboard::FsMachine)

        submission = pass do
          next unless command = hg.occupied_place?(fs.addr, fs.node.command)
          next unless response = hg.empty_place?(fs.addr, fs.node.response)

          Submission::Some.new(fs, command, response)
        end
        submission ||= Submission::None.new(fs)

        submissions = overview.put_if_absent(machine) { [] of Submission::Any }
        submissions << submission
      end

      overview.each do |machine, submissions|
        observations = epoch.worldboard.observations(Worldboard::FsResponse, id: machine.id)

        commands = Set(Term).new

        submissions.each do |submission|
          next unless submission.is_a?(Submission::Some)
          next if observations.any? { |observation| observation.command == submission.command.value }

          commands << submission.command.value
        end

        machine.step(commands)

        submissions.each do |submission|
          readout = machine.readout

          reply = Rack.txn

          pass do
            next unless submission.is_a?(Submission::Some)
            next unless observation = observations.find { |observation| observation.command == submission.command.value }

            reply = Rack.txn(
              submission.command.write(Term.rep),
              submission.response.write(Term.rep(observation.response)),
            )
          end

          txns << Rack.txn(
            Rack.txn(submission.fs, {2, readout}),
            reply,
          )
        end
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield command
      yield response
    end
  end

  module Timing
    include IGnd

    UNIVERSE = Random::Secure.rand(UInt64)

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end

    defcase Sequencer,
      original : Term,
      period : Time::Span,
      includes: {Timing}

    class Sequencer
      def self.signature : NodeSignature
        NodeSignature::SigSequencer
      end
    end

    defcase Ticker,
      original : Term,
      period : Time::Span,
      step : Term::Num,
      state : Term::Num,
      includes: {Timing}

    class Ticker
      def self.signature : NodeSignature
        NodeSignature::SigTicker
      end
    end

    defcase Timesource,
      original : Term,
      period : Time::Span,
      target : Term,
      message : Term,
      includes: {Timing}

    class Timesource
      def self.signature : NodeSignature
        NodeSignature::SigTimesource
      end

      def each_edge(& : Term ->) : Nil
        yield target
      end
    end

    defcase Lfo,
      original : Term,
      period : Time::Span,
      waveform : Waveform,
      includes: {Timing}

    class Lfo
      def self.signature : NodeSignature
        NodeSignature::SigLfo
      end
    end

    defcase PendingTimer,
      original : Term,
      delay : Time::Span,
      includes: {Timing}

    class PendingTimer
      def self.signature : NodeSignature
        NodeSignature::SigPendingTimer
      end
    end

    defcase WaitingTimer,
      original : Term,
      delay : Time::Span,
      universe : UInt64,
      deadline : Time::Span,
      includes: {Timing}

    class WaitingTimer
      def self.signature : NodeSignature
        NodeSignature::SigWaitingTimer
      end
    end

    defcase PendingCountdown,
      original : Term,
      delay : Time::Span,
      rate : Time::Span,
      includes: {Timing}

    class PendingCountdown
      def self.signature : NodeSignature
        NodeSignature::SigPendingCountdown
      end
    end

    defcase WaitingCountdown,
      original : Term,
      delay : Time::Span,
      rate : Time::Span,
      universe : UInt64,
      deadline : Time::Span,
      includes: {Timing}

    class WaitingCountdown
      def self.signature : NodeSignature
        NodeSignature::SigWaitingCountdown
      end
    end

    defcase Clock,
      original : Term,
      rate : Time::Span,
      format : Time::Format,
      location : Time::Location,
      includes: {Timing}

    class Clock
      def self.signature : NodeSignature
        NodeSignature::SigClock
      end
    end

    def self.crossingcnt(checkpoint : Time::Span, now : Time::Span, period : Time::Span) : Int64
      if period.zero?
        # Zero period should make it always cross.
        1i64
      else
        previous = (checkpoint / period).floor.to_i64
        current = (now / period).floor.to_i64
        current - previous
      end
    end

    def self.freq?(term : Term) : Float64?
      Term.case(term) do
        # |@ rack.lfo.freq
        #
        # |@pattern
        # (±freq hz)
        # (±freq Hz)
        #
        # |@block
        # Specifies a frequency in hertz.
        #
        # |@example
        # ```wwml
        # (440 Hz)
        # ```
        matchpi %{(±freq hz)}, %{(±freq Hz)} do
          freq.to(Float64)
        end

        # |@ rack.lfo.freq
        #
        # |@pattern
        # (±freq khz)
        # (±freq kHz)
        #
        # |@block
        # Specifies a frequency in kilohertz.
        #
        # |@example
        # ```wwml
        # (10 kHz)
        # ```
        matchpi %{(±freq khz)}, %{(±freq kHz)} do
          freq.to(Float64) * 1000
        end

        otherwise { }
      end
    end

    alias Waveform = SinWave | SawUpWave | SawDnWave | TriWave | PulseWave

    defrecord SinWave, freq : Float64, offset : Float64, amplitude : Float64
    defrecord SawUpWave, freq : Float64
    defrecord SawDnWave, freq : Float64
    defrecord TriWave, freq : Float64
    defrecord PulseWave, freq : Float64, duty : Float64

    def self.waveform?(waveform : Term) : Waveform?
      Term.case(waveform) do
        # |@ rack.lfo.waveform
        #
        # |@pattern
        # (sin freq_ ⍊ offset⋮ 1/2 amplitude⋮ 1/2)
        #
        # |@key freq rack.lfo.freq
        # The frequency of the wave.
        #
        # |@key offset
        # The offset of the wave.
        #
        # |@key amplitude
        # The amplitude of the wave.
        #
        # |@block
        # Defines a sine waveform.
        #
        # |@example
        # ```wwml
        # (sin (440 Hz))
        # (sin (1 Hz) offset: 0 amplitude: 1)
        # ```
        matchpi(
          %{(sin freqQ_ ⍊ offset⋮ 1/2 amplitude⋮ 1/2)},
          offset: Float64,
          amplitude: Float64,
        ) do
          next unless freq = freq?(freqQ)

          SinWave.new(freq, offset, amplitude)
        end

        # |@ rack.lfo.waveform
        #
        # |@pattern
        # (saw freq_ ⍊ direction_: (%optional up (%any up dn)))
        #
        # |@key freq rack.freq
        # The frequency of the wave.
        #
        # |@key direction
        # Whether the saw should be rising (`up`) or falling (`dn`).
        #
        # |@block
        # Defines a sawtooth waveform.
        #
        # |@example
        # ```wwml
        # (saw (10 Hz))
        # (saw (10 Hz) direction: dn)
        # ```

        matchpi %{(saw freqQ_ ⍊ direction: (%optional up up))} do
          next unless freq = freq?(freqQ)

          SawUpWave.new(freq)
        end

        matchpi %{(saw freqQ_ ⍊ direction: dn)} do
          next unless freq = freq?(freqQ)

          SawDnWave.new(freq)
        end

        # |@ rack.lfo.waveform
        #
        # |@pattern
        # [tri freq_]
        #
        # |@key freq rack.freq
        # The frequency of the wave.
        #
        # |@block
        # Defines a triangle waveform.
        #
        # |@example
        # ```wwml
        # (tri (10 Hz))
        # ```
        matchpi %{[tri freqQ_]} do
          next unless freq = freq?(freqQ)

          TriWave.new(freq)
        end

        # |@ rack.lfo.waveform
        #
        # |@pattern
        # (pulse freq_ ⍊ duty⋮ 1/2)
        #
        # |@key freq rack.freq
        # The frequency of the wave.
        #
        # |@key duty
        # The fraction of each cycle spent in the high state.
        #
        # |@block
        # Defines a pulse waveform.
        #
        # |@example
        # ```wwml
        # (pulse (1 Hz))
        # (pulse (10 Hz) duty: 1/5)
        # ```
        matchpi %{(pulse freqQ_ ⍊ duty⋮ 1/2)}, duty: Float64 do
          next unless freq = freq?(freqQ)

          PulseWave.new(freq, duty)
        end

        otherwise { }
      end
    end

    def self.sample(waveform : SinWave, now : Time::Span) : Float64?
      # Calculate how many cycles have passed.
      cycles = now.total_seconds * waveform.freq
      # Take the fractional part, e.g. 1.⏏23⏏, telling us how far we are
      # into the current cycle.
      phase = cycles - cycles.floor
      waveform.offset + waveform.amplitude*Math.sin(Math::TAU * phase)
    end

    def self.sample(waveform : SawUpWave, now : Time::Span) : Float64?
      cycles = now.total_seconds * waveform.freq
      phase = cycles - cycles.floor
      phase # Ramp is just phase
    end

    def self.sample(waveform : SawDnWave, now : Time::Span) : Float64?
      cycles = now.total_seconds * waveform.freq
      phase = cycles - cycles.floor
      1.0f64 - phase
    end

    def self.sample(waveform : TriWave, now : Time::Span) : Float64?
      cycles = now.total_seconds * waveform.freq
      phase = cycles - cycles.floor
      1.0f64 - (2*phase - 1.0f64).abs
    end

    def self.sample(waveform : PulseWave, now : Time::Span) : Float64?
      cycles = now.total_seconds * waveform.freq
      phase = cycles - cycles.floor
      phase < waveform.duty ? 0.0f64 : 1.0f64
    end

    private def freq?(term : Term) : Float64?
      Term.case(term) do
        # |@ rack.lfo.freq
        #
        # |@pattern
        # (±freq hz)
        # (±freq Hz)
        #
        # |@block
        # Specifies a frequency in hertz.
        #
        # |@example
        # ```wwml
        # (440 Hz)
        # ```
        matchpi %{(±freq hz)}, %{(±freq Hz)} do
          freq.to(Float64)
        end

        # |@ rack.lfo.freq
        #
        # |@pattern
        # (±freq khz)
        # (±freq kHz)
        #
        # |@block
        # Specifies a frequency in kilohertz.
        #
        # |@example
        # ```wwml
        # (10 kHz)
        # ```
        matchpi %{(±freq khz)}, %{(±freq kHz)} do
          freq.to(Float64) * 1000
        end

        otherwise { }
      end
    end

    def self.location?(term : Term) : Time::Location?
      Term.case(term) do
        matchpi %{local} do
          Time::Location.local
        end

        matchpi %{utc} do
          Time::Location::UTC
        end

        matchpi %{_string} do
          Time::Location.load?(term.to(String))
        end

        otherwise { }
      end
    rescue Time::Error
      # TODO: Log it or something...
    end
  end

  module Slot
    defcase Empty, original : Term, call : Term, includes: {IGnd}

    class Empty
      def self.signature : NodeSignature
        NodeSignature::SigSlotEmpty
      end

      def merge_policy : MergePolicy
        MergeDiff.new(0u32)
      end

      def each_edge(& : Term ->) : Nil
      end
    end

    defcase Occupied, original_dict : Term::Dict, call : Term, fanout : NodeFanout, includes: {IGroup}

    class Occupied
      def self.signature : NodeSignature
        NodeSignature::SigSlotOccupied
      end

      def map(& : Node -> Node) : Occupied
        Occupied.new(@original_dict, @call, @fanout.map { |child| yield child })
      end
    end
  end

  defcase TemplateLeaf,
    original : Term,
    alloy : Alloy::CompiledTemplate,
    includes: {IGnd}

  class TemplateLeaf
    def self.signature : NodeSignature
      NodeSignature::SigTemplateLeaf
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  # Representations of `rack.sensor` nodes.
  abstract class Sensor
    include IGnd

    getter original : Term
    getter tspace : Term
    getter pattern : M1::Op::Any

    def initialize(@original, @tspace, @pattern)
    end

    def self.signature : NodeSignature
      Single.signature | SingleTemplate.signature | View.signature |
        ViewTemplate.signature | Batch.signature | BatchTemplate.signature |
        Queue.signature | QueueTemplate.signature | Journal.signature
    end

    def self.each(root : Root, &fn : Sensor, NodeAddr ->) : Nil
      Rack.walk(root, Sensor) do |appearance, addr|
        fn.call(appearance, addr)
        true # continue
      end
    end

    defrecord StagingStimulus,
      percept : Term,
      features : Term::Dict

    defrecord Stimulus,
      percept : Term,
      features : Term::Dict,
      clear : -> Txn

    def self.match?(pattern : M1::Op::Any, value : Term) : StagingStimulus?
      return unless M1.probably_matches?(pattern, value)
      return unless env = M1.match?(Term[], pattern, value)

      if env.empty?
        # If pattern makes no captures, percept is the matchee.
        StagingStimulus.new(value, env)
      elsif env.size == 1
        # If pattern makes one capture, percept is the value of that capture.
        _, match = env.ee.first
        StagingStimulus.new(match, env)
      else
        # If pattern makes many captures, percept is the env itself.
        StagingStimulus.new(Term.of(env), env)
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    class Single < Sensor
      def self.signature : NodeSignature
        NodeSignature::SigSensorSingle
      end

      def each_edge(& : Term ->) : Nil
      end
    end

    class SingleTemplate < Sensor
      getter tgt : Term
      getter template : Alloy::CompiledTemplate

      def initialize(@original, @tspace, @pattern, @tgt, @template)
      end

      def self.signature : NodeSignature
        NodeSignature::SigSensorSingleTemplate
      end

      def each_edge(& : Term ->) : Nil
        yield tgt
      end
    end

    class View < Sensor
      def self.signature : NodeSignature
        NodeSignature::SigSensorView
      end

      def each_edge(& : Term ->) : Nil
      end
    end

    class ViewTemplate < Sensor
      getter tgt : Term
      getter template : Alloy::CompiledTemplate

      def initialize(@original, @tspace, @pattern, @tgt, @template)
      end

      def self.signature : NodeSignature
        NodeSignature::SigSensorViewTemplate
      end

      def each_edge(& : Term ->) : Nil
        yield tgt
      end
    end

    class Batch < Sensor
      def self.signature : NodeSignature
        NodeSignature::SigSensorBatch
      end

      def each_edge(& : Term ->) : Nil
      end
    end

    class BatchTemplate < Sensor
      getter tgt : Term
      getter template : Alloy::CompiledTemplate

      def initialize(@original, @tspace, @pattern, @tgt, @template)
      end

      def self.signature : NodeSignature
        NodeSignature::SigSensorBatchTemplate
      end

      def each_edge(& : Term ->) : Nil
        yield tgt
      end
    end

    class Queue < Sensor
      def self.signature : NodeSignature
        NodeSignature::SigSensorQueue
      end

      def each_edge(& : Term ->) : Nil
      end
    end

    class QueueTemplate < Sensor
      getter tgt : Term
      getter template : Alloy::CompiledTemplate

      def initialize(@original, @tspace, @pattern, @tgt, @template)
      end

      def self.signature : NodeSignature
        NodeSignature::SigSensorQueueTemplate
      end

      def each_edge(& : Term ->) : Nil
        yield tgt
      end
    end

    class Journal < Sensor
      def self.signature : NodeSignature
        NodeSignature::SigSensorJournal
      end

      def each_edge(& : Term ->) : Nil
      end
    end
  end

  # Representations of `rack.appearance` nodes.
  abstract class Appearance
    include IGnd

    getter original : Term
    getter tspace : Term

    def initialize(@original, @tspace)
    end

    def self.signature : NodeSignature
      Standalone.signature | Dependent.signature
    end

    # :nodoc:
    defrecord StimulateContext, hg : Hypergraph, sensor : Sensor, fn : Sensor::Stimulus ->

    # Attempts to stimulate *ctx*'s sensor using the given standalone *appearance*.
    private def self.stimulate_leaf(ctx : StimulateContext, addr : Rack::NodeAddr, appearance : Appearance::Standalone) : Nil
      return unless staging_stimulus = Sensor.match?(ctx.sensor.pattern, appearance.value)

      clear = -> do
        # (appearance _ ⏏_⏏) -> (appearance _)
        Rack.txn(NodeRef.new(addr, appearance), {2, nil}).as(Txn)
      end

      stimulus = Sensor::Stimulus.new(staging_stimulus.percept, staging_stimulus.features, clear)
      ctx.fn.call(stimulus)
    end

    # Attempts to stimulate *ctx*'s sensor using the given dependent *appearance*.
    private def self.stimulate_leaf(ctx : StimulateContext, addr : Rack::NodeAddr, appearance : Appearance::Dependent) : Nil
      return unless src = ctx.hg.occupied_place?(addr, appearance.src)
      return unless staging_stimulus = Sensor.match?(ctx.sensor.pattern, src.value)

      clear = -> do
        src.write(Term.rep)
      end

      stimulus = Sensor::Stimulus.new(staging_stimulus.percept, staging_stimulus.features, clear)
      ctx.fn.call(stimulus)
    end

    private def self.stimulate(ctx : StimulateContext, addr : Rack::NodeAddr, node : Node) : Nil
      if node.is_a?(Appearance)
        return unless ctx.sensor.tspace == node.tspace

        stimulate_leaf(ctx, addr, node)
        return
      end

      case node
      in IInert, IGnd
      in Mixture, Scope
        stimulate(ctx, addr, node.successor)
      in IParent, Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(Appearance)
        return unless summary.tspaces.probably_includes?(ctx.sensor.tspace)

        case node
        in IParent
          node.fanout.each_node_with_key do |child, key|
            stimulate(ctx, addr.append(key), child)
          end
        in Guard
          return unless node.passable?(ctx.hg, addr)

          stimulate(ctx, addr, node.successor)
        end
      end
    end

    # Calls *fn* with stimuli matching the given *sensor*. Stimuli are found by
    # inspecting appearances in *root*.
    def self.stimulate(root : Root | Inert, matching sensor : Sensor, &fn : Sensor::Stimulus ->) : Nil
      return if root.is_a?(Inert)

      hg = Hypergraph.new(root)
      ctx = StimulateContext.new(hg, sensor, fn)
      addr = NodeAddr.empty
      stimulate(ctx, addr, root)
    end

    alias Event = Appeared | Disappeared

    defrecord Appeared, percept : Term
    defrecord Disappeared, percept : Term

    # TODO: Optimize this -- somehow -- with the help of summaries on *older* and *newer*.
    def self.diff(older : Root | Inert, newer : Root | Inert, matching sensor : Sensor, &fn : Event ->) : Nil
      pred = Set(Term).new
      stimulate(older, matching: sensor) do |stimulus|
        pred << stimulus.percept
      end

      succ = Set(Term).new
      stimulate(newer, matching: sensor) do |stimulus|
        succ << stimulus.percept
      end

      pred.each do |percept|
        next if percept.in?(succ)
        fn.call(Disappeared.new(percept))
      end

      succ.each do |percept|
        next if percept.in?(pred)
        fn.call(Appeared.new(percept))
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    class Standalone < Appearance
      getter value : Term

      def initialize(@original, @tspace, @value)
      end

      def self.signature : NodeSignature
        NodeSignature::SigAppearanceStandalone
      end

      def each_edge(& : Term ->) : Nil
      end
    end

    class Dependent < Appearance
      getter src : Term

      def initialize(@original, @tspace, @src)
      end

      def self.signature : NodeSignature
        NodeSignature::SigAppearanceDependent
      end

      def each_edge(& : Term ->) : Nil
        yield src
      end
    end
  end

  class Resource
    include IGnd

    getter original : Term
    getter query : ResourceService::Query

    def initialize(@original, @query)
    end

    def self.signature : NodeSignature
      NodeSignature::SigResource
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  class PathReading
    include IGnd

    getter original : Term
    getter path : NormalPath

    def initialize(@original, @path)
    end

    def self.signature : NodeSignature
      NodeSignature::SigPathReading
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  class PathReport
    include IGnd

    getter original : Term
    getter path : NormalPath

    def initialize(@original, @path)
    end

    def self.signature : NodeSignature
      NodeSignature::SigPathReport
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  class CwdReport
    include IGnd

    getter original : Term

    def initialize(@original)
    end

    def self.signature : NodeSignature
      # Reuse the same signature since this node is rather rare, and we
      # don't want to waste a signature slot on it.
      NodeSignature::SigPathReport
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  class Database
    include IGnd

    getter original : Term
    getter stmt : Term
    getter uri : URI
    getter response : Term

    def initialize(@original, @stmt, @uri, @response)
    end

    def self.signature : NodeSignature
      NodeSignature::SigDatabase
    end

    module Submission
      alias Any = None | Some

      defrecord None, db : NodeRef(Database)
      defrecord Some, db : NodeRef(Database), stmt : Place::Occupied, response : Place::Empty
    end

    def self.advance(epoch : ContextEpoch, hg : Hypergraph, txns : Array(Txn)) : Nil
      overview = {} of Worldboard::DatabaseMachine => Array(Submission::Any)
      overview.compare_by_identity

      hg.each(Database) do |db|
        machine = epoch.worldboard.single?(Worldboard::DatabaseMachine)
        machine ||= epoch.worldboard.spawn(Worldboard::DatabaseMachine, db.node.uri)

        submission = pass do
          next unless stmt = hg.occupied_place?(db.addr, db.node.stmt)
          next unless response = hg.empty_place?(db.addr, db.node.response)

          Submission::Some.new(db, stmt, response)
        end
        submission ||= Submission::None.new(db)

        submissions = overview.put_if_absent(machine) { [] of Submission::Any }
        submissions << submission
      end

      overview.each do |machine, submissions|
        observations = epoch.worldboard.observations(Worldboard::DatabaseResult, id: machine.id)

        stmts = Set(Term).new

        submissions.each do |submission|
          next unless submission.is_a?(Submission::Some)
          next if observations.any? { |observation| observation.stmt == submission.stmt.value }

          stmts << submission.stmt.value
        end

        machine.step(stmts)

        submissions.each do |submission|
          readout = machine.readout

          reply = Rack.txn

          pass do
            next unless submission.is_a?(Submission::Some)
            next unless observation = observations.find { |observation| observation.stmt == submission.stmt.value }

            reply = Rack.txn(
              submission.stmt.write(Term.rep),
              submission.response.write(Term.rep(observation.result)),
            )
          end

          txns << Rack.txn(
            Rack.txn(submission.db, {2, readout}),
            reply,
          )
        end
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield stmt
      yield response
    end
  end

  def path?(term : Term) : NormalPath?
    Term.case(term) do
      matchpi %{_string} do
        term.to(NormalPath)
      end

      matchpi %{(/ _string*)} do
        path = Path["/"]
        parts = term.items.move(1)
        parts.each do |part|
          path /= part.to(String)
        end
        NormalPath.new(path)
      end

      otherwise { }
    end
  end

  # Represents the toplevel circuit.
  defcase Root, original_dict : Term::Dict, fanout : NodeFanout, includes: {ICircuit}

  class Root
    def leaf : Node
      Inert.new(original)
    end

    def map(& : Node -> Node) : Root
      Root.new(@original_dict, @fanout.map { |child| yield child })
    end
  end

  # Represents the summary of a parent node. We use such summaries to
  # speed up search and traversal. Summaries allow us to take all sorts
  # of shortcuts.
  defrecord Summary,
    content : NodeSignature,
    toplevel_rule_digest : UInt64,
    tspaces : TermSet64,
    edges : TermSet256,
    maxlevel : UInt32,
    copying: true

  struct Summary
    def self.new : Summary
      new(
        maxlevel: 0u32,
        content: NodeSignature::None,
        tspaces: TermSet64.new,
        edges: TermSet256.new,
        toplevel_rule_digest: 0u64,
      )
    end

    def self.with(**kwargs) : Summary
      new.copy_with(**kwargs)
    end

    def self.union(a : Summary, b : Summary) : Summary
      maxlevel = Math.max(a.maxlevel, b.maxlevel)
      content = a.content | b.content
      tspaces = a.tspaces | b.tspaces
      edges = a.edges | b.edges
      # FIXME: In theory we should combine with an unordered operator here, but I'm
      # afraid the result isn't going to be particularly strong. We don't use strong
      # hashes to begin with -- for now -- so using something commutative here is
      # probably going to result in an incredibly low quality hash. Even though
      # there are very few rules -- their number isn't expected to exceed thousands --
      # we still want to have an OK hash here.
      toplevel_rule_digest = Int.mix(a.toplevel_rule_digest, b.toplevel_rule_digest)
      new(content, toplevel_rule_digest, tspaces, edges, maxlevel)
    end

    def includes?(cls : T.class) forall T
      !(@content & T.signature).none?
    end

    def probably_includes?(cls : T.class, edge : Term) forall T
      signature = T.signature
      return false if (@content & signature).none?
      return false unless @edges.probably_includes?(edge)

      true
    end
  end

  def summarize(node : IInert) : Summary
    Summary.new
  end

  def summarize(node : Rule) : Summary
    # Extend cached summary.
    node.summary.copy_with(toplevel_rule_digest: node.digest)
  end

  def summarize(node : Sensor) : Summary
    # Extend cached summary.
    node.summary.copy_with(tspaces: node.summary.tspaces | TermSet64.new.add(node.tspace))
  end

  def summarize(node : Appearance::Standalone) : Summary
    # Extend cached summary.
    node.summary.copy_with(tspaces: node.summary.tspaces | TermSet64.new.add(node.tspace))
  end

  def summarize(node : Appearance::Dependent) : Summary
    # Extend cached summary.
    node.summary.copy_with(tspaces: node.summary.tspaces | TermSet64.new.add(node.tspace))
  end

  def summarize(node : IGnd) : Summary
    node.summary # Use cached summary for performance
  end

  def summarize(node : Mixture | Guard) : Summary
    summarize(node.successor)
  end

  def summarize(node : Scope) : Summary
    node.summary # Use cached summary for performance
  end

  def summarize(node : ICircuit) : Summary
    summary = Summary.union(node.fanout.summary, summarize(node.leaf))
    summary.copy_with(maxlevel: summary.maxlevel + 1)
  end

  def summarize(node : IGroup) : Summary
    summary = node.fanout.summary
    summary.copy_with(content: summary.content | node.class.signature)
  end

  def summarize(nodes : Slice(Node)) : Summary
    nodes.reduce(Summary.new) do |summary, node|
      Summary.union(summary, summarize(node))
    end
  end

  abstract struct Recognizer
    # We have to distinguish between worlds and nodes. Otherwise, e.g., a world
    # on the prior frame, can be included as an inert term on the next frame,
    # and it'll be recognized as a world due to the cache -- we definitely don't
    # want that!
    alias CacheKey = WorldKey | NodeKey

    defrecord NodeKey, original : Term
    defrecord WorldKey, original : Term

    getter token : Term::Num

    def initialize(@token)
      @cache = DependentCache(CacheKey, Node).new
    end

    # :nodoc:
    def editor?(term : Term) : Bool
      # (I candidate_number)
      return false unless dict = term.as_d?
      return false unless dict.itemsonly? && dict.itemsize == 2

      head, _ = dict
      return false unless head == SYM_IBEAM

      _, candidate = dict
      candidate == @token
    end

    # :nodoc:
    SYM_IBEAM = Term[:I]

    # :nodoc:
    SYM_EDITOR_SUMMARY = Term::Dict::Summary.of(Term.of(SYM_IBEAM))

    # Returns `true` if there is one or more editor in *world*.
    #
    # This function inspects *world* itself, its entries if it is a dict
    # and so on, recursively (until *limit* is exhausted).
    def editing?(world : Term, limit : UInt32 = UInt32::MAX) : Bool
      if limit.zero?
        return false # not editing
      end

      unless dict = world.as_d?
        return false # not editing
      end

      unless dict.probably_includes?(SYM_IBEAM)
        return false # not editing
      end

      if editor?(world)
        return true # editing
      end

      # Use guided descent to speed up search.
      dict.each_entry(SYM_EDITOR_SUMMARY) do |_, value|
        if editing?(value, limit - 1)
          return true # editing
        end
      end

      false # not editing
    end

    def recognize_world(world : Term) : Root | Inert
      # Even though caching the entire world might seem pointless, there are several
      # good reasons to do it. Here are two:
      #
      # - Duplicated consecutive recognize() calls, which are more frequent in practice
      #   than one might imagine, become dirt cheap.
      #
      # - Library recognize()s, which we are forced to do on every single step(), become
      #   dirt cheap in the vast majority of cases. Otherwise there's the risk of having
      #   to construct a new Root, and recursively recognize() its (possibly numerous)
      #   children -- even though each child is likely in cache, the whole affair is still
      #   quite expensive.
      result = @cache.put_if_absent(WorldKey.new(world)) { recognize_world!(world) }
      result.as?(Root) || result.as?(Inert) || raise "BUG: cached WorldKey is neither Root nor Inert"
    end

    private def recognize_world!(world : Term) : Root | Inert
      unless document = world.as_d?
        return Inert.new(world)
      end

      children = document.items.to_readonly_slice { |node| recognize(node) }
      range = 0u32...document.uitemsize
      Root.new(document, NodeFanout.new(children, range))
    end

    def recognize(original : Term) : Node
      @cache.put_if_absent(NodeKey.new(original)) do
        recognize!(original).as(Node)
      end
    end

    abstract def recognize!(original : Term) : Node

    def sweep : Nil
      # TODO: Sweep in a smarter way E.g. if vertexcnt goes over 512 we do a sweep,
      # and size reduces, we earn some "credits" and while we have "credits" we can
      # wait until sweeping again. Or something like that. This thing also reminds
      # me of a homeostat, which we wouldn't want to thrash around the threshold.
      return if @cache.vertexcnt < 512
      @cache.sweep
    end
  end

  struct DefaultRecognizer < Recognizer
    def recognize!(original : Term) : Node
      Rack.recognize!(self, original)
    end
  end

  # :nodoc:
  SYM_SEQ = Term[:seq]
  # :nodoc:
  SYM_EXCLUSIVE = Term[:exclusive]
  # :nodoc:
  SYM_SURFACE = Term[:surface]
  # :nodoc:
  SYM_ARENA = Term[:arena]
  # :nodoc:
  SYM_SPACE = Term[:space]

  def merge_policy?(name : Term::Sym) : MergePolicy?
    # |@ rack.[merge policy]
    #
    # |@summary
    # Ways to handle conflicting patches to `rack.cell`s and some other nodes.
    #
    # |@block
    # A node's *merge policy* is its preferred way of handling many simultaneous
    # patches to itself (i.e., when two or more patches are made to the same node
    # within the same tick).
    #
    # The simplest merge policy (and the default one for most nodes) is `exclusive`,
    # which basically forbids making many simultaneous patches to a node.
    #
    # The smarest merge strategies involve the term diff algorithm. Do note that
    # *conflicting inserts* in particular (inserts at the same spot made by different
    # parties) can be problematic: batch order is retained; but batches are ordered
    # among themselves lexicographically.

    case name
    when SYM_SEQ
      # |@ rack.[merge policy]
      #
      # |@pattern
      # seq
      #
      # |@block
      # Accepts the patch that contains the *minimum* candidate term among
      # competing patches. Minimum is not necessarily lexicographical minimum;
      # the kind of minimum we use varies with term type. For numbers, it'd be
      # the arithmetic minimum. For strings, it'd be the lexicographical minimum.
      # And so on. See `ww.[term order]` to learn more.
      MergeSeq.new
    when SYM_EXCLUSIVE
      # |@ rack.[merge policy]
      #
      # |@pattern
      # exclusive
      #
      # |@block
      # Accepts a single patch. If there are two or more competing patches, rejects
      # all of them.
      #
      # NOTE: This policy is the default policy for the vast majority of nodes.
      MergeDiff.new(depth_limit: 0u32)
    when SYM_SURFACE
      # |@ rack.[merge policy]
      #
      # |@pattern
      # surface
      #
      # |@block
      # Smart (diff-based) merge of competing patches to the node itself (e.g. `(foo 1 2)` ->
      # `(foo 1 2 ⏏3⏏)`; its "surface"). Deeper dictionaries are treated atomically.
      MergeDiff.new(depth_limit: 1u32)
    when SYM_ARENA
      # |@ rack.[merge policy]
      #
      # |@pattern
      # arena
      #
      # |@block
      # Smart (diff-based) merge of competing patches to the node itself (e.g. `(foo 1 2)` ->
      # `(foo 1 2 ⏏3⏏)`; its "surface"), or to its immediate dictionary children (e.g. `(foo (1 2))` ->
      # `(foo (1 2 ⏏3⏏))`). Deeper dictionaries are treated atomically.
      MergeDiff.new(depth_limit: 2u32)
    when SYM_SPACE
      # |@ rack.[merge policy]
      #
      # |@pattern
      # space
      #
      # |@block
      # Smart (diff-based) effectively unlimited deep merge of patches.
      MergeDiff.new(depth_limit: UInt32::MAX)
    end
  end

  alias Replacer = ZeroReplacer | OneReplacer | ManyReplacer

  defrecord ZeroReplacer
  defrecord OneReplacer, update : Term? -> Term, part : Term?, smart: true
  defrecord ManyReplacer, update : Term? -> Term

  private def replacer(pattern : Term, capture : Term, whole : Term, *, splice : Bool = false) : Replacer
    env_trace_lists = M1.matches_and_traces(Term[], M1.operator(pattern), whole)
    if env_trace_lists.empty?
      return ZeroReplacer.new
    end

    if env_trace_list = env_trace_lists.single?
      env, log_list = env_trace_list
      part0 = env[capture]?
    end

    update = ->(part1 : Term?) do
      case part1
      in Nil
        backspec = Term[].with({capture}, Term[]) # {(capture): ()}
      in Term
        key = capture
        if splice
          key = Term.of({capture})
        end

        if part1.type.dict? || part1.type.symbol?
          backspec = Term[].with(key, {:"^verbatim", part1})
        else
          # Do not waste time doing ^verbatim stuff on terms that cannot cause
          # us trouble: booleans, numbers, etc.
          backspec = Term[].with(key, part1)
        end
      end

      backmap = {env_trace_lists, backspec}
      rep = M1.backmapR({backmap}, whole)
      Term.collapse(rep)
    end

    if env_trace_list.nil?
      assert part0.nil?
      return ManyReplacer.new(update)
    end

    OneReplacer.new(update, part0)
  end

  private def keyset(rules : Enumerable(Term)) : Set(Term)
    keys = Set(Term).new

    rules.each do |rule|
      Term.case(rule) do
        matchpi %{[(%any rule backmap) (%'%layer _ side_dict) _]} do
          side.each_entry(in: Term::Dict.pairspart) do |key, _|
            next unless keysym = key.as_sym?
            next if keysym.prefixed_by?('#')

            keys << key
          end
        end

        matchpi %{[(%any rule backmap) pattern_dict _]} do
          pattern.each_entry(in: Term::Dict.pairspart) do |key, _|
            next unless keysym = key.as_sym?
            next if keysym.prefixed_by?('#')

            keys << key
          end
        end

        otherwise { }
      end
    end

    keys
  end

  # Recognizes *original* using the Rack recognizer, and the children of *original*
  # (if any) using the given *recognizer*.
  def recognize!(recognizer : Recognizer, original : Term) : Node
    Term.case(original) do
      matchpi %{[cell @edge_]} do
        continue if recognizer.editing?(original)

        policy = MergeDiff.new(0u32)
        Cell::Empty.new(original, policy, edge)
      end

      matchpi %{[cell @edge_ term_]} do
        continue if recognizer.editing?(original)

        policy = MergeDiff.new(0u32)
        Cell::Occupied.new(original, policy, edge, term)
      end

      matchpiT %{[cell (policyQ_symbol @edge_)]} do
        continue if recognizer.editing?(original)
        continue unless policy = merge_policy?(policyQ)

        Cell::Empty.new(original, policy, edge)
      end

      matchpiT %{[cell (policyQ_symbol @edge_) term_]} do
        continue if recognizer.editing?(original)
        continue unless policy = merge_policy?(policyQ)

        Cell::Occupied.new(original, policy, edge, term)
      end

      matchpi %{[cell (edge←(%'edge capture_) pattern_) whole0_]} do
        continue if recognizer.editing?(original)

        case replacer = replacer(pattern, capture, whole0)
        in ZeroReplacer
          continue
        in OneReplacer
          part0 = replacer.part?
        in ManyReplacer
        end

        defn = Term.of(:cell, edge, part0)

        fold = ->(mix : Term) do
          Term.case(mix) do
            matchpi %{(cell @_)} do
              if part0
                Term.morph(original, {2, replacer.update.call(nil)})
              else
                original # Was absent, is absent.
              end
            end

            matchpi %{(cell @_ part1_)} do
              if part0 == part1
                original # Was present, is present, is equal.
              else
                Term.morph(original, {2, replacer.update.call(part1)})
              end
            end
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      matchpi %{[feed (%group edges_ (%past @_ min: 3))]} do
        continue if recognizer.editing?(original)

        defn = Term::Dict.build do |commit|
          commit << :group
          edges.items.each_cons_pair do |a, b|
            commit << Term.of(:feed, a, b)
          end
        end

        Mixture.new(original, recognizer.recognize(Term.of(defn)), ->(mix : Term) { original })
      end

      matchpi(
        %{[feed (srcQ_ items) dstQ_]},
        %{[feed (not _*) (srcQ_ items) dstQ_]},
      ) do
        continue if recognizer.editing?(original)

        continue unless src = Feed.src?(srcQ)
        continue unless dst = Feed.dst_list?(dstQ)

        inhibitors = Slice(Feed::Inhibitor).empty
        if original.itemsize == 4 # Second pattern matched.
          _, not = original
          inhibitorsQ = not.items.move(1)
          continue unless inhibitors = Feed.inhibitor_list?(inhibitorsQ)
        end

        Feed::Distribute.new(original, inhibitors, src, dst)
      end

      matchpi(
        %{[feed srcQ_ dstQ_]},
        %{[feed (not _*) srcQ_ dstQ_]},
      ) do
        continue if recognizer.editing?(original)

        inhibitors = Slice(Feed::Inhibitor).empty
        if original.itemsize == 4 # Second pattern matched.
          _, not = original
          inhibitorsQ = not.items.move(1)
          continue unless inhibitors = Feed.inhibitor_list?(inhibitorsQ)
        end

        src = Feed.src?(srcQ)
        dst = Feed.dst?(dstQ)

        # (feed @u @v)
        if src && dst
          return Feed::Transfer.new(original, inhibitors, src, dst)
        end

        # (feed @u (@v @w))
        if src && (dst_list = Feed.dst_list?(dstQ))
          return Feed::Broadcast.new(original, inhibitors, src, dst_list)
        end

        # (feed (@u @v) @w)
        if dst && (src_list = Feed.src_list?(srcQ))
          return Feed::Aggregate.new(original, inhibitors, src_list, dst)
        end

        # (feed (@x @y) (@a @b))
        pass do
          next unless src_list = Feed.src_list?(srcQ)
          next unless dst_list = Feed.dst_list?(dstQ)
          next unless src_list.size == dst_list.size
          return Feed::ParallelTransfer.new(original, inhibitors, src_list, dst_list)
        end

        continue
      end

      matchpi %{[discard @edge_]} do
        continue if recognizer.editing?(original)

        Discard::Unconditional.new(original, edge)
      end

      matchpi %{[discard @edge_ patternQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Discard::Conditional.new(original, edge, pattern)
      end

      matchpi %{[reading @edge_]}, %{[reading @edge_ _]} do
        continue if recognizer.editing?(original)

        Reading.new(original, edge)
      end

      matchpi %{[group _*]} do
        # rack.group can be edited live. We don't disable it.

        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Group.new(original.as_d, NodeFanout.new(children, range))
      end

      # |@ rack.probe
      #
      # |@pattern
      # [probe children_*]
      #
      # |@key children rack
      # Zero or more child nodes.
      #
      # |@summary
      # A group-like node that helps to debug the circuit.
      #
      # |@block
      # `probe`s are picked up by Rack "shells" to let you print only the parts
      # of your circuit that interest you, instead of dumping the entire circuit
      # and leaving you to figure things out.
      #
      # The metaphor is that of an electrical probe: you attach it to parts
      # of the circuit that you're interested in observing, and get live
      # readouts of what's happening there.
      #
      # For Rack, `probe` acts like `rack.group`. Rack "shells" such as irack
      # and MxRack "pick up" probes when they are configured appropriately (usually
      # by passing the `--probe` flag). They then print `probe` nodes in
      # the terminal instead of printing the entire circuit.
      #
      # |@example
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (probe
      #   (cell @x 100))
      # (cell @y)
      # (feed @x @y @x)
      #
      # ;; Prints in the terminal for Frame 1:
      #
      # (probe (cell @x))
      #
      # ;; Prints in the terminal for Frame 2:
      #
      # (probe (cell @x 100))
      #
      # ;; ...
      # ```
      matchpi %{[probe _*]} do
        # rack.probe can be edited live. We don't disable it.

        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Probe.new(original.as_d, NodeFanout.new(children, range))
      end

      matchpiT %{[module bindings_dict _*]} do
        # rack.module can be edited live (including bindings). We don't disable it.

        scope = ScopeClosedExcept.new(bindings)
        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 2u32...original.uitemsize
        group = Group.new(original.as_d, NodeFanout.new(children, range))
        Scope.new(original, scope, group)
      end

      matchpi %{[locals localsQ←((%past @_ min: 0)) _*]} do
        # rack.locals can be edited live (including bindings). We don't disable it.

        locals = localsQ.items.to_readonly_slice(&.itself)
        scope = ScopeOpenExcept.new(locals)
        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 2u32...original.uitemsize
        group = Group.new(original.as_d, NodeFanout.new(children, range))
        Scope.new(original, scope, group)
      end

      matchpi %{[transfer (@src_ patternQ_ @dst_) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Transfer::One.new(original, src, dst, pattern, template)
      end

      matchpi %{[transfer (srcsQ←((%past @_ min: 1)) patternQ_ @dst_) templateQ_]} do
        continue if recognizer.editing?(original)

        inhibitors = Slice(Term).empty
        srcs = srcsQ.items.to_readonly_slice(&.itself)
        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Transfer::Many.new(original, inhibitors, srcs, dst, pattern, template)
      end

      matchpi %{[transfer (not←(not (%past @_ min: 0)) srcsQ←((%past @_ min: 1)) patternQ_ @dst_) templateQ_]} do
        continue if recognizer.editing?(original)

        inhibitorsQ = not.items.move(1)
        inhibitors = inhibitorsQ.to_readonly_slice(&.itself)
        srcs = srcsQ.items.to_readonly_slice(&.itself)
        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Transfer::Many.new(original, inhibitors, srcs, dst, pattern, template)
      end

      matchpi %{[view (@src_ patternQ_ @dst_) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        nops = SyncLRU(Term::Str, Bool).new(capacity: 8)
        View::One.new(original, src, dst, pattern, template, nops)
      end

      matchpi %{[view (srcsQ←((%past @_ min: 1)) patternQ_ @dst_) templateQ_]} do
        continue if recognizer.editing?(original)

        srcs = srcsQ.items.to_readonly_slice(&.itself)
        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        nops = SyncLRU(Term::Str, Bool).new(capacity: 8)
        View::Many.new(original, srcs, dst, pattern, template, nops)
      end

      matchpi %{[view (@src_ patternQ_ (over @dst_)) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        nops = SyncLRU(Term::Str, Bool).new(capacity: 8)
        View::OneOver.new(original, src, dst, pattern, template, nops)
      end

      matchpi %{[view (srcsQ←((%past @_ min: 1)) patternQ_ (over @dst_)) templateQ_]} do
        continue if recognizer.editing?(original)

        srcs = srcsQ.items.to_readonly_slice(&.itself)
        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        nops = SyncLRU(Term::Str, Bool).new(capacity: 8)
        View::ManyOver.new(original, srcs, dst, pattern, template, nops)
      end

      matchpiT %{[delay countdown←(%number u32) successor_]} do
        continue if recognizer.editing?(original)

        Delay.new(original, countdown, successor)
      end

      matchpi %{[device _*]} do
        # rack.device can be edited live. We don't disable it.

        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Device.new(original.as_d, NodeFanout.new(children, range))
      end

      matchpi(
        %{[circuit @header_ children0_*]},
        %{[circuit header←(_symbol @_) children0_*]},
      ) do
        continue if recognizer.editing?(header)

        if children0.empty?
          defn = Term.of(:cell, header)
        else
          defn = Term.of(:cell, header, children0)
        end

        fold = ->(mix : Term) do
          Term.of_case(mix) do
            matchpi %{(cell _ children1←[_*])} do
              original.replace(2...original.itemsize, Term.rep(children1.items))
            end

            otherwise do
              original.replace(2...original.itemsize, Term.rep)
            end
          end
        end

        children = children0.items.to_readonly_slice { |child| recognizer.recognize(child) }
        range = 2u32...original.uitemsize
        leaf = Mixture.new(original, recognizer.recognize(defn), fold)
        Circuit.new(original.as_d, NodeFanout.new(children, range), leaf)
      end

      matchpi %{[circuit (edge←(%'edge capture_) pattern_) children0_*]} do
        continue if recognizer.editing?(edge) || recognizer.editing?(pattern)

        replacer = replacer(pattern, capture, children0)

        children = children0.items.to_readonly_slice { |child| recognizer.recognize(child) }
        range = 2u32...original.uitemsize

        # Mismatch
        if replacer.is_a?(ZeroReplacer)
          leaf = Inert.new(original)
          return Circuit.new(original.as_d, NodeFanout.new(children, range), leaf)
        end

        case replacer
        in OneReplacer
          defn = Term.of(:cell, edge, replacer.part?)
        in ManyReplacer
          defn = Term.of(:cell, edge)
        end

        fold = ->(mix : Term) do
          children1 = Term.case(mix) do
            matchpi %{(cell @_)} { replacer.update.call(nil) }
            matchpi %{(cell @_ part1_)} { replacer.update.call(part1) }
          end

          Term.of(original.replace(2...original.itemsize, Term.rep(children1.items)))
        end

        leaf = Mixture.new(original, recognizer.recognize(defn), fold)

        Circuit.new(original.as_d, NodeFanout.new(children, range), leaf)
      end

      matchpi %{[node @header_]}, %{[node header←(_symbol @_)]} do
        continue if recognizer.editing?(header)

        defn = Term.of(:cell, header)

        fold = ->(mix : Term) do
          Term.of_case(mix) do
            matchpi %{(cell _)} { original }
            matchpi %{(cell _ value1_)} { Term.morph(original, {2, value1}) }
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      matchpi(
        %{[node @header_ child0_]},
        %{[node header←(_symbol @_) child0_]},
      ) do
        continue if recognizer.editing?(header) || recognizer.editing?(child0, limit: 1)

        defn = Term.of(:group, {:cell, header, child0}, {:group, child0})

        fold = ->(mix : Term) do
          Term.case(mix) do
            # New child arrived. Higher priority.
            matchpi %{(group (cell _ child1_) _)} do
              continue if child0 == child1

              Term.morph(original, {2, child1})
            end

            # Cell was erased. Higher priority.
            matchpi %{(group (cell _) _)} do
              Term.morph(original, {2, nil})
            end

            # If cell did not change, update from group content.
            matchpi %{(group _ (group child1_))} do
              Term.morph(original, {2, child1})
            end
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      matchpi(
        %{[node (spec←edge←(%'edge capture_) pattern_) child0_]},
        %{[node (spec←(edge←(%'edge capture_)) pattern_) child0_]},
      ) do
        continue if recognizer.editing?(spec) || recognizer.editing?(pattern) || recognizer.editing?(child0, limit: 1)

        # (@x) should splice
        # @x should not splice
        replacer = replacer(pattern, capture, child0, splice: !spec.same?(edge))

        if replacer.is_a?(ZeroReplacer)
          children = Slice[recognizer.recognize(child0)]
          range = 2u32...3u32
          return Group.new(original.as_d, NodeFanout.new(children, range))
        end

        case replacer
        in OneReplacer
          defn = Term.of(:group, {:cell, edge, replacer.part?}, child0)
        in ManyReplacer
          defn = Term.of(:group, {:cell, edge}, child0)
        end

        fold = ->(mix : Term) do
          Term.case(mix) do
            matchpi %{(group (cell _) child1_)} do
              if replacer.is_a?(OneReplacer) && replacer.part?.nil?
                Term.morph(original, {2, child1})
              else
                Term.morph(original, {2, replacer.update.call(nil)})
              end
            end

            matchpi %{(group (cell _ part1_) child1_)} do
              if replacer.is_a?(OneReplacer) && replacer.part? == part1
                Term.morph(original, {2, child1})
              else
                Term.morph(original, {2, replacer.update.call(part1)})
              end
            end
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      matchpi(
        %{[nodes @header_ children0_*]},
        %{[nodes header←(_symbol @_) children0_*]},
      ) do
        continue if recognizer.editing?(header)

        if children0.empty?
          defn = Term.morph(original, {0, :group}, {1, {:cell, header}})
        else
          defn = Term.morph(original, {0, :group}, {1, {:cell, header, children0}})
        end

        fold = ->(mix : Term) do
          Term.of_case(mix) do
            matchpi %{[group (cell _ children1←(_*)) _*]} do
              continue if children0 == children1

              original.replace(2...original.itemsize, Term.rep(children1.items))
            end

            matchpi %{[group _ children1_*]} do
              original.replace(2...original.itemsize, Term.rep(children1.items))
            end

            matchpi %{[group (cell _) _*]} do
              original.replace(2...original.itemsize, Term.rep)
            end
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      matchpi(<<-'WWML', min: Int32) do
      [queue (@front_ @back_
               ⍊ min_: (%optional 1 (%number +i32!))
                 max_: (%optional ∞ (%any° (%number +i32!) ∞)))
        buffer0_dict]
      WWML
        continue if recognizer.editing?(original)

        defn = Term::Dict.build do |commit|
          commit << :group

          # Check if we can dequeue.
          if 0 < min <= buffer0.itemsize
            commit << Term.of(:cell, {:seq, front}, buffer0.items.first, front: true)
          end

          # Check if we can enqueue.
          if max == Term.of(:∞) || buffer0.itemsize < max.to(Int32)
            commit << Term.of(:cell, {:seq, back}, back: true)
          end
        end

        fold = ->(mix : Term) do
          buffer1 = buffer0

          Term.case(mix) do
            # Dequeue.
            matchpi %{⟨(cell _ ⍊ front)⟩} do
              buffer1 = buffer1.rest
              continue
            end

            # Sync.
            matchpi %{⟨(cell _ x_ ⍊ front)⟩} do
              buffer1 = Term.morph(buffer1, {0, x})
              continue
            end

            # Enqueue.
            matchpi %{⟨(cell _ x_ ⍊ back)⟩} do
              buffer1 = buffer1.append(x)
              continue
            end

            otherwise { }
          end

          Term.morph(original, {2, buffer1})
        end

        Mixture.new(original, recognizer.recognize(Term.of(defn)), fold)
      end

      matchpi %{[guard (@edge_) _*]} do
        continue if recognizer.editing?(edge)

        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |child| recognizer.recognize(child) }
        range = 2u32...original.uitemsize
        successor = Group.new(original.as_d, NodeFanout.new(children, range))
        Guard::Empty.new(original, edge, successor)
      end

      matchpi %{[guard (@edge_ patternQ_) _*]} do
        continue if recognizer.editing?(edge) || recognizer.editing?(patternQ)

        pattern = M1.operator(patternQ)
        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |child| recognizer.recognize(child) }
        range = 2u32...original.uitemsize
        successor = Group.new(original.as_d, NodeFanout.new(children, range))
        Guard::Occupied.new(original, edge, pattern, successor)
      end

      matchpi %{[parity (@lhs_ rhsQ_) _*]} do
        continue if recognizer.editing?(original)
        continue unless rhs = Parity.rhs?(rhsQ)

        backsysQ = original.items.move(2)
        keys = keyset(rules: backsysQ)

        templateQ = Term::Dict.build do |commit|
          keys.each do |key|
            commit.with(key, {:edge, key})
          end
        end
        template = EdgeTemplate.recognize(templateQ)

        backsys = backsysQ.to_compact_readonly_slice do |item|
          Term.matchpiT?(item, %{[backmap pattern_ backspec_dict]}) do
            {M1.operator(pattern), backspec}
          end
        end

        Parity.new(original, lhs, rhs, template, templateQ, backsys)
      end

      # |@ rack.alias
      #
      # |@pattern
      # [alias src_ @tgt_]
      # [alias (not inhibitors_*) src_ @tgt_]
      #
      # |@key src rack.alias.src
      # Specifies the source place.
      #
      # |@key tgt rack.[edge]
      # Specifies the target edge (name of the alias).
      #
      # |@key inhibitors rack.[edge]
      # A list of zero or more edges whose occupancy should inhibit the `alias` node
      # (render it inactive for that frame).
      #
      # |@summary
      # A primitive for introducing place edge indirection.
      #
      # |@block
      # Defines directly or conditionally an *alias* of a place edge, which lets you
      # refer to multiple things (predominantly mutually exclusive things) with
      # the same edge.
      #
      # An alternative explanation is that aliases introduce indirection without
      # needing to introduce actual intermediate places.
      #
      # |@example
      # The simplest kind of alias is the *direct* one:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (cell @x 100)
      # (cell @y)
      # (alias @x @x-alias)
      # (feed @x-alias @y @x-alias)
      #
      # ;; Frame 1
      #
      # (cell @x)
      # (cell @y 100)
      # (alias @x @x-alias)
      # (feed @x-alias @y @x-alias)
      #
      # ;; Frame 2
      #
      # (cell @x 100)
      # (cell @y)
      # (alias @x @x-alias)
      # (feed @x-alias @y @x-alias)
      #
      # ;; ...
      # ```
      #
      # Aliases may require that the source place is occupied:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (cell @x 100)
      # (cell @y)
      # (alias (some @x) @x-alias)
      # (feed @x-alias @y @x-alias)
      #
      # ;; Frame 1
      #
      # (cell @x)
      # (cell @y 100)
      # (alias (some @x) @x-alias)
      # (feed @x-alias @y @x-alias)
      # ```
      #
      # This example terminates because the alias is no longer active in Frame 1.
      # `@x` is empty, and the alias requires there to be `(some @x)`. So the alias
      # is disabled. Thus, nothing can make progress in Frame 1.
      #
      # An alias can have places whose occupancy it is inhibited by. Inhibitors are
      # important in defining mutually exclusive aliases.
      #
      # The following is a *conflict* (multiple definitions of `@a`) because
      # the second alias is too unrestricted. Consider the following. The first
      # alias disables itself if `@y` is occupied. So if `@y` is empty, the first
      # alias is active. The second alias is always active — it's just a direct link
      # to `@y`. So in case `@y` is empty, both aliases are active. This is a conflict,
      # so `@a` remains undefined.
      #
      # ```wwml
      # (alias (not @y) @x @a)
      # (alias @y @a)
      # ```
      #
      # On the other hand, the following works:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (alias (not @y) @x @a)
      # (alias (some @y) @a)
      # (discard @a)
      #
      # (cell @x 100)
      # (cell @y)
      #
      # ;; Frame 1
      #
      # ;; ...
      # (cell @x)
      # (cell @y)
      # ```
      #
      # Here, `@x` acts as a "fallback" for `@y`. While `@y` is empty, `@x` catches
      # all reads and writes to `@a`. When `@y` becomes occupied, `@a` immediately
      # switches its definition to it.
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (alias (not @y) @x @a)
      # (alias (some @y) @a)
      # (discard @a)
      #
      # (cell @x)
      # (cell @y 100)
      #
      # ;; Frame 1
      #
      # ;; ...
      # (cell @x)
      # (cell @y)
      # ```

      matchpi %{[alias srcQ_ @tgt_]} do
        continue if recognizer.editing?(original)
        continue unless src = Alias.src?(srcQ)

        inhibitors = Slice(Term).empty
        Alias.new(original, inhibitors, src, tgt)
      end

      matchpi %{[alias (not (%group inhibitorsQ_ (%past @_ min: 0))) srcQ_ @tgt_]} do
        continue if recognizer.editing?(original)
        continue unless src = Alias.src?(srcQ)

        inhibitors = inhibitorsQ.items.to_readonly_slice(&.itself)
        Alias.new(original, inhibitors, src, tgt)
      end

      matchpi %{[part (@src_ dst←(%'edge capture_)) patternQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Part::Backmap.new(original, src, dst, capture, pattern)
      end

      matchpi %{[part (src←(%'edge whole_) dst←(%'edge capture_)) [backmap _ _] _*]} do
        continue if recognizer.editing?(original)

        backsysQ = original.items.move(2)
        backsys = backsysQ.to_compact_readonly_slice do |item|
          Term.matchpiT?(item, %{[backmap pattern_ backspec_dict]}) do
            {M1.operator(pattern), backspec}
          end
        end
        Part::Backsys.new(original, src, dst, whole, capture, backsys)
      end

      matchpi %{[backsys @target_ _*]} do
        continue if recognizer.editing?(original)

        backsysQ = original.items.move(2)
        backsys = backsysQ.to_compact_readonly_slice do |item|
          Term.matchpiT?(item, %{[backmap pattern_ backspec_dict]}) do
            {M1.operator(pattern), backspec}
          end
        end

        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Backsys::Single.new(original, target, backsys, nop)
      end

      matchpi %{[backsys [backmap _ _] _*]} do
        continue if recognizer.editing?(original)

        keys = keyset(rules: original.items.move(1))

        # Synthesize template based on the keys we've found.
        templateQ = Term::Dict.build do |commit|
          keys.each do |key|
            commit.with(key, {:edge, key})
          end
        end
        template = EdgeTemplate.recognize(templateQ)

        backsysQ = original.items.move(1)
        backsys = backsysQ.to_compact_readonly_slice do |item|
          Term.matchpiT?(item, %{[backmap pattern_ backspec_dict]}) do
            {M1.operator(pattern), backspec}
          end
        end

        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Backsys::Template.new(original, template, templateQ, backsys, nop)
      end

      matchpiT %{[backsys templateQ_dict _*]} do
        continue if recognizer.editing?(original)

        template = EdgeTemplate.recognize(templateQ)
        backsysQ = original.items.move(2)
        backsys = backsysQ.to_compact_readonly_slice do |item|
          Term.matchpiT?(item, %{[backmap pattern_ backspec_dict]}) do
            {M1.operator(pattern), backspec}
          end
        end

        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Backsys::Template.new(original, template, templateQ, backsys, nop)
      end

      matchpi %{[log (@edge_ ⍊ limit_: (%optional 10 (%number +i32))) _*]}, limit: Int32 do
        continue if recognizer.editing?(original)

        history = original.items.move(2)

        defn = Term.of(:reading, edge)

        fold = ->(mix : Term) do
          Term.case(mix) do
            matchpi %{(reading @_ value_)} do
              continue if history.last? == value

              if limit.zero?
                original
              elsif history.size + 1 > limit
                # (log (@x limit: 2) 100 200)    300
                # (log (@x limit: 2) ⏏100⏏ 200)  300
                # (log (@x limit: 2) ⏏⏏ 200)     300
                # (log (@x limit: 2) 200 300)  <-/
                Term.of(original.replace(2, Term.rep).append(value))
              else
                Term.of(original.append(value))
              end
            end

            otherwise do
              original # Leave the original as-is if @edge is absent or unchanged.
            end
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      # NOTE: The changes node cannot detect changes made upstream of *edge*. It
      # can only detect changes made at *edge* or downstream of *edge*.
      matchpi(<<-'WWML') do
      [changes spec←(behavior←(%any sync async) @edge_
         ⍊ limit: (%optional ∞ limitQ←(%any° ∞ (%number u32)))
           maxdepth: (%optional ∞ maxdepthQ←(%any° ∞ (%number u32))))
        _*]
      WWML
        continue if recognizer.editing?(original)

        case behavior
        when Term.of(:async)
          writable = true
        when Term.of(:sync)
          writable = original.itemsize == 2 # (changes _)
        else
          unreachable
        end

        limit = limitQ == Term.of(:∞) ? UInt32::MAX : limitQ.to(UInt32)
        maxdepth = maxdepthQ == Term.of(:∞) ? UInt32::MAX : maxdepthQ.to(UInt32)
        defn = Changes.new(original, edge, maxdepth, writable)

        # We cannot enforce changes `limit` deeper in the implementation, so we have
        # to do it here.
        fold = ->(mix : Term) do
          result = original

          extra = mix.uitemsize - original.uitemsize
          batch = mix.items.last(extra)
          case batch.size
          when 0
          when 1
            result = result.append(batch.first)
          else
            result = result.append(Term[batch].prepend(:txn))
          end

          # (changes _ ⏏ops_*⏏)
          if result.uitemsize - 2 >= limit
            # (changes _ ⏏_⏏ ops_*) -> (changes _ ops_*)
            result = result.replace(2u32...result.uitemsize - limit, Term.rep)
          end

          Term.of(result)
        end

        Mixture.new(original, defn, fold)
      end

      matchpi %{[form header←(%any° @edge_ (@edge_)) _*]} do
        continue if recognizer.editing?(header)

        policy = MergeDiff.new(0u32)
        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |child| recognizer.recognize(child) }
        range = 2u32...original.uitemsize
        uniform = header != edge # @edge is not uniform, (@edge) is uniform
        Form.new(original.as_d, policy, edge, NodeFanout.new(children, range), uniform)
      end

      matchpiT %{[form (policyQ_symbol header←(%any° @edge_ (@edge_))) _*]} do
        continue if recognizer.editing?(header)
        continue unless policy = merge_policy?(policyQ)

        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |child| recognizer.recognize(child) }
        range = 2u32...original.uitemsize
        uniform = header != edge # @edge is not uniform, (@edge) is uniform
        Form.new(original.as_d, policy, edge, NodeFanout.new(children, range), uniform)
      end

      matchpi %{[outlet specQ_]} do
        continue if recognizer.editing?(original)
        continue unless spec = Outlet.spec?(specQ)

        Outlet::Empty.new(original, spec)
      end

      matchpi %{[outlet specQ_ value_]} do
        continue if recognizer.editing?(original)
        continue unless spec = Outlet.spec?(specQ)

        Outlet::Occupied.new(original, spec, value)
      end

      matchpi %{[field specQ_]} do
        continue if recognizer.editing?(original)
        continue unless spec = Field.spec?(specQ)

        Field::Empty.new(original, spec)
      end

      matchpi %{[field specQ_ value_]} do
        continue if recognizer.editing?(original)
        continue unless spec = Field.spec?(specQ)

        Field::Occupied.new(original, spec, value)
      end

      matchpi(
        %{[manipulator header←(@edge_ -> _*) child0_]},
        %{[manipulator header←(@edge_ _ -> _*) child0_]},
      ) do
        continue if recognizer.editing?(header) || recognizer.editing?(child0, limit: 1)

        defn = Term.of(:group, Term.morph(original, {0, :manipulable}), child0)

        fold = ->(mix : Term) do
          Term.case(mix) do
            # New value arrived. Higher priority.
            matchpi %{(group [_ _ child1_] _)} do
              continue if child0 == child1

              Term.morph(original, {2, child1})
            end

            # New value computed.
            matchpi %{(group _ child1_)} do
              Term.morph(original, {2, child1})
            end
          end
        end

        Mixture.new(original, recognizer.recognize(defn), fold)
      end

      matchpi %{[manipulable (edge←(%'edge capture_) -> partsQ_*) child_]} do
        selectorQ = Term.of(:"%let", capture, :_)
        selector = M1.operator(selectorQ)

        parts = partsQ.items.to_readonly_slice { |pattern| M1.operator(pattern) }
        winning_env_trace_lists = parts.leftmost? do |part|
          env_trace_lists = M1.matches_and_traces(Term[], part, child)
          env_trace_lists.present? ? env_trace_lists : nil
        end
        continue if winning_env_trace_lists.nil?

        Manipulable.new(original, edge, selector, winning_env_trace_lists, child)
      end

      matchpi %{[manipulable (@edge_ selectorQ_ -> partsQ_*) child_]} do
        selector = M1.operator(selectorQ)

        parts = partsQ.items.to_readonly_slice { |pattern| M1.operator(pattern) }
        winning_env_trace_lists = parts.leftmost? do |part|
          env_trace_lists = M1.matches_and_traces(Term[], part, child)
          env_trace_lists.present? ? env_trace_lists : nil
        end
        continue if winning_env_trace_lists.nil?

        Manipulable.new(original, edge, selector, winning_env_trace_lists, child)
      end

      matchpi %{[supervisor (@tasks_ @task_ keypQ_ - @pool_ ⍊ reference_: (%optional @reference @_)) template_*]} do
        continue if recognizer.editing?(original)

        keyp = M1.operator(keypQ)
        Supervisor.new(original, tasks, reference, task, keyp, Supervisor::DevicePool.new(pool), template.as_d)
      end

      matchpi %{[supervisor (@tasks_ @task_ keypQ_ - @pool_ bindings_dict ⍊ reference_: (%optional @reference @_)) template_*]} do
        continue if recognizer.editing?(original)

        keyp = M1.operator(keypQ)
        Supervisor.new(original, tasks, reference, task, keyp, Supervisor::ModulePool.new(pool, bindings.as_d), template.as_d)
      end

      matchpiT %{[parser (@src_ -> top_symbol -> @dst_) grammarQ_*]} do
        continue if recognizer.editing?(original)

        error = nil
        grammar = ParseKit.flatten(ParseKit.grammar(grammarQ))
        grammar_digest = Term.digest(grammarQ)
        cache = SyncLRU(Term::Str, Parser::Result).new(capacity: 8)
        Parser::Transfer.new(original, src, dst, error, grammar, grammar_digest, top, cache)
      end

      matchpiT %{[parser (@src_ -> top_symbol -> @dst_ / @error_) grammarQ_*]} do
        continue if recognizer.editing?(original)

        grammar = ParseKit.flatten(ParseKit.grammar(grammarQ))
        grammar_digest = Term.digest(grammarQ)
        cache = SyncLRU(Term::Str, Parser::Result).new(capacity: 8)
        Parser::Transfer.new(original, src, dst, error, grammar, grammar_digest, top, cache)
      end

      matchpiT %{[parser (@src_ - top_symbol - @dst_) grammarQ_*]} do
        continue if recognizer.editing?(original)

        error = nil
        grammar = ParseKit.flatten(ParseKit.grammar(grammarQ))
        grammar_digest = Term.digest(grammarQ)
        cache = SyncLRU(Term::Str, Parser::Result).new(capacity: 8)
        Parser::View.new(original, src, dst, error, grammar, grammar_digest, top, cache)
      end

      matchpiT %{[parser (@src_ - top_symbol - @dst_ / @error_) grammarQ_*]} do
        continue if recognizer.editing?(original)

        grammar = ParseKit.flatten(ParseKit.grammar(grammarQ))
        grammar_digest = Term.digest(grammarQ)
        cache = SyncLRU(Term::Str, Parser::Result).new(capacity: 8)
        Parser::View.new(original, src, dst, error, grammar, grammar_digest, top, cache)
      end

      matchpiT %{[rewriter (@src_ -> specQ_ -> @dst_) data_*]} do
        continue if recognizer.editing?(original)

        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        Rewriter::Transfer.new(original, src, dst, rewriter, cache)
      end

      matchpiT %{[rewriter (@src_ - specQ_ - @dst_) data_*]} do
        continue if recognizer.editing?(original)

        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        Rewriter::View.new(original, src, dst, rewriter, cache)
      end

      matchpiT %{[rewriter ((@src_ @version_) - specQ_ - @dst_) data_*]} do
        continue if recognizer.editing?(original)

        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        Rewriter::VersionedView.new(original, src, version, dst, rewriter, cache)
      end

      matchpiT %{[rewriter ((@src_ @version_) -> specQ_ - @dst_) data_*]} do
        continue if recognizer.editing?(original)

        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        Rewriter::AsymmetricVersionedView.new(original, src, version, dst, rewriter, cache)
      end

      matchpiT %{[rewriter (specQ_ - @target_) data_*]} do
        continue if recognizer.editing?(original)

        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Rewriter::RegimeTarget.new(original, target, rewriter, cache, nop)
      end

      matchpiT %{[rewriter (specQ_ - templateQ_dict) data_*]} do
        continue if recognizer.editing?(original)

        template = EdgeTemplate.recognize(templateQ)
        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Rewriter::RegimeTemplate.new(original, template, templateQ, rewriter, cache, nop)
      end

      matchpi %{[rewriter specQ_ (%group data_ [(%any rule backmap) _*] _*)]} do
        continue if recognizer.editing?(original)

        keys = keyset(rules: original.items.move(2))

        templateQ = Term::Dict.build do |commit|
          keys.each do |key|
            commit.with(key, {:edge, key})
          end
        end

        template = EdgeTemplate.recognize(templateQ)
        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Rewriter::RegimeTemplate.new(original, template, templateQ, rewriter, cache, nop)
      end

      matchpi %{[rewriter specQ_ (%group data_ [stage _*] _*)]} do
        continue if recognizer.editing?(original)

        keys = Set(Term).new
        stages = original.items.move(2)
        stages.each do |stage|
          keys.concat(keyset(stage.items.move(1)))
        end

        templateQ = Term::Dict.build do |commit|
          keys.each do |key|
            commit.with(key, {:edge, key})
          end
        end

        template = EdgeTemplate.recognize(templateQ)
        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Rewriter::RegimeTemplate.new(original, template, templateQ, rewriter, cache, nop)
      end

      matchpi %{[rewriter (%group data_ [step _ _*] _*)]} do
        continue if recognizer.editing?(original)

        keys = Set(Term).new
        steps = original.items.move(1)
        steps.each do |step|
          keys.concat(keyset(step.items.move(2)))
        end

        specQ = Term.of(:chainR)
        templateQ = Term::Dict.build do |commit|
          keys.each do |key|
            commit.with(key, {:edge, key})
          end
        end

        template = EdgeTemplate.recognize(templateQ)
        rewriter, cache = Rewriter.rewriter_and_cache(specQ, data)
        nop = SyncLRU(Term::Str, Bool).new(capacity: 8)
        Rewriter::RegimeTemplate.new(original, template, templateQ, rewriter, cache, nop)
      end

      # status can be:
      #   - starting
      #   - executing
      #   - ready
      matchpi %{[fs (@command_ -> @response_) _?]} do
        continue if recognizer.editing?(original)

        Fs.new(original, command, response)
      end

      matchpi %{[sequencer periodQ_ _*]} do
        continue if recognizer.editing?(original)

        continue unless period = DurationLanguage.decode?(periodQ)

        Timing::Sequencer.new(original, period)
      end

      matchpi %{[ticker (%layer periodQ_ {| step⋮ 1}) ±state]} do
        continue if recognizer.editing?(original)
        continue unless period = DurationLanguage.decode?(periodQ)

        Timing::Ticker.new(original, period, step.as_n, state.as_n)
      end

      matchpi %{[timesource (periodQ_ @edge_) message_]} do
        continue if recognizer.editing?(original)
        continue unless period = DurationLanguage.decode?(periodQ)

        Timing::Timesource.new(original, period, edge, message)
      end

      matchpi %{[lfo (periodQ_ waveformQ_) _?]} do
        continue if recognizer.editing?(original)
        continue unless period = DurationLanguage.decode?(periodQ)
        continue unless waveform = Timing.waveform?(waveformQ)

        Timing::Lfo.new(original, period, waveform)
      end

      matchpi %{[timer delayQ_ start]} do
        continue if recognizer.editing?(original)
        continue unless delay = DurationLanguage.decode?(delayQ)

        Timing::PendingTimer.new(original, delay)
      end

      matchpi %{[timer delayQ_ (wait instant_string)]}, instant: String do
        continue if recognizer.editing?(original)
        continue unless delay = DurationLanguage.decode?(delayQ)

        parts = instant.split(':', limit: 2)
        continue unless parts.size == 2

        universe, deadline_ns = parts
        continue unless universe = universe.to_u64?(base: 62)
        continue unless deadline_ns = deadline_ns.to_u64?(base: 62)

        deadline = deadline_ns.nanoseconds

        Timing::WaitingTimer.new(original, delay, universe, deadline)
      end

      # |@example
      # ```wwml
      # (node @countdown
      #   (countdown (10 s rate: (33 ms)) start))
      #
      # (cell @display)
      #
      # (backsys
      #   {¦ countdown: (countdown _ ready) display_}
      #     <> {(display): ()}
      #
      #   {¦ countdown: (countdown [±t s] (wait ±progress _)) ⋮display}
      #     <> {display: ^(let* ((remaining-ms (* (* t 1000) (- 1 (exact progress))))
      #                          (centiseconds (floor (/ remaining-ms 10)))
      #                          (minutes (floor (/ centiseconds 6000)))
      #                          (seconds (mod (floor (/ centiseconds 100)) 60))
      #                          (milliseconds (mod (floor remaining-ms) 1000)))
      #                     "⸢(zeropad minutes 2)⸣:⸢(zeropad seconds 2)⸣.⸢(zeropad milliseconds 3)⸣")})
      # ```

      matchpi %{[countdown (%layer delayQ_ {| rate: rateQ_}) start]} do
        continue if recognizer.editing?(original)
        continue unless delay = DurationLanguage.decode?(delayQ)
        continue unless rate = DurationLanguage.decode?(rateQ)

        Timing::PendingCountdown.new(original, delay, rate)
      end

      matchpi %{[countdown (%layer delayQ_ {| rate: rateQ_}) (wait _number instant_string)]}, instant: String do
        continue if recognizer.editing?(original)
        continue unless delay = DurationLanguage.decode?(delayQ)
        continue unless rate = DurationLanguage.decode?(rateQ)

        parts = instant.split(':', limit: 2)
        continue unless parts.size == 2

        universe, deadline_ns = parts
        continue unless universe = universe.to_u64?(base: 62)
        continue unless deadline_ns = deadline_ns.to_u64?(base: 62)

        deadline = deadline_ns.nanoseconds
        Timing::WaitingCountdown.new(original, delay, rate, universe, deadline)
      end

      matchpi %{[clock (formatQ_string rate: rateQ_ location: locationQ_) _?]}, formatQ: String do
        continue if recognizer.editing?(original)
        continue unless rate = DurationLanguage.decode?(rateQ)
        continue unless location = Timing.location?(locationQ)

        format = Time::Format.new(formatQ, location)
        Timing::Clock.new(original, rate, format, location)
      end

      matchpi %{[rule patternQ_ body←[slot templateQ_]]} do
        continue if recognizer.editing?(original)

        digest = Term.hashcode(Term.of(original.itemspart))
        normal = M1.normal(patternQ)
        specificity = M1.specificity(normal)
        pattern = M1.operator(normal)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Rule.new(original, digest, pattern, specificity, Rule::CallTemplate.new(body, template))
      end

      matchpiT %{[rule patternQ_ body←[component bindings_dict _*]]} do
        continue if recognizer.editing?(original)

        digest = Term.hashcode(Term.of(original.itemspart))
        normal = M1.normal(patternQ)
        specificity = M1.specificity(normal)
        pattern = M1.operator(normal)
        childrenQ = body.items.move(2)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        Rule.new(original, digest, pattern, specificity, Rule::ComponentTemplate.new(bindings, children))
      end

      matchpi %{[rule patternQ_ templateQ_]} do
        continue if recognizer.editing?(original)

        digest = Term.hashcode(Term.of(original.itemspart))
        normal = M1.normal(patternQ)
        specificity = M1.specificity(normal)
        pattern = M1.operator(normal)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Rule.new(original, digest, pattern, specificity, Rule::AlloyTemplate.new(template))
      end

      matchpi %{[slot call_]} do
        continue if recognizer.editing?(original)

        Slot::Empty.new(original, call)
      end

      matchpi %{[slot call_ childQ_]} do
        continue if recognizer.editing?(call)

        children = Slice[recognizer.recognize(childQ)]
        range = 2u32...3u32
        Slot::Occupied.new(original.as_d, call, NodeFanout.new(children, range))
      end

      matchpi %{[template _*]} do
        continue if recognizer.editing?(original)

        templateQ = Term.morph(original, {0, :group})
        template = Alloy.compile(Alloy.recognize(templateQ))
        TemplateLeaf.new(original, template)
      end

      # |@ rack.sensor
      #
      # |@summary
      # Sensors match appearances in a termspace.

      # |@ rack.sensor
      #
      # |@pattern
      # [sensor (view tspace_ pattern_)]
      # [sensor (view tspace_ pattern_) percepts←(_*)]
      #
      # |@key tspace
      # The name of the termspace the sensor should be a member of.
      #
      # |@key pattern m1.operator
      # The pattern that matches appearances in the termspace. It can make
      # zero or more captures.
      #
      # - *Zero captures*: the appearance's value becomes a percept in *view*.
      # - *One capture*: the value of that capture becomes a percept in *view*.
      # - *Two or more captures*: the dictionary of captures becomes a percept in *view*.
      #
      # |@key percepts
      # Percepts matching the pattern. Unknown if missing. Empty if none.
      #
      # |@block
      # Maintains a view of zero or more matching appearances. The appearances
      # themselves are not affected by this type of sensor.
      #
      # |@example
      # No matching appearances:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (sensor (view local _number))
      #
      # ;; Frame 1
      #
      # (sensor (view local _number) ())
      # ```
      #
      # One matching appearance:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (sensor (view local _number))
      # (appearance local 100)
      #
      # ;; Frame 1
      #
      # (sensor (view local _number) (100))
      # (appearance local 100)
      # ```
      #
      # Multiple matching appearances:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (sensor (view local _number))
      # (appearance local 100)
      # (appearance local 200)
      # (appearance local 300)
      #
      # ;; Frame 1
      #
      # (sensor (view local _number) (100 200 300))
      # (appearance local 100)
      # (appearance local 200)
      # (appearance local 300)
      # ```
      #
      # Changing appearance:
      #
      # ```wwml
      # ;; Frame 0 (seed)
      #
      # (sensor (view local _number))
      # (appearance (local @count))
      # (cell @count 0)
      # (backsys @count ±n <> {n: ^(+ n 1)})
      #
      # ;; Frame 1
      #
      # (sensor (view local _number) (0))
      # (appearance (local @count))
      # (cell @count 1)
      # (backsys @count ±n <> {n: ^(+ n 1)})
      #
      # ;; Frame 2
      #
      # (sensor (view local _number) (1))
      # (appearance (local @count))
      # (cell @count 2)
      # (backsys @count ±n <> {n: ^(+ n 1)})
      #
      # ;; ...
      # ```
      matchpi %{[sensor (view tspace_ patternQ_) _?]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Sensor::View.new(original, tspace, pattern)
      end

      matchpi %{[sensor (view tspace_ patternQ_ @tgt_) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Sensor::ViewTemplate.new(original, tspace, pattern, tgt, template)
      end

      matchpi %{[sensor (batch tspace_ patternQ_)]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Sensor::Batch.new(original, tspace, pattern)
      end

      matchpi %{[sensor (batch tspace_ patternQ_ @tgt_) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Sensor::BatchTemplate.new(original, tspace, pattern, tgt, template)
      end

      matchpi %{[sensor (queue tspace_ patternQ_) _*]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Sensor::Queue.new(original, tspace, pattern)
      end

      matchpi %{[sensor (queue tspace_ patternQ_ @tgt_) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Sensor::QueueTemplate.new(original, tspace, pattern, tgt, template)
      end

      matchpi %{[sensor (journal tspace_ patternQ_) _*]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Sensor::Journal.new(original, tspace, pattern)
      end

      matchpi %{[sensor (tspace_ patternQ_)]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        Sensor::Single.new(original, tspace, pattern)
      end

      matchpi %{[sensor (tspace_ patternQ_ @tgt_) templateQ_]} do
        continue if recognizer.editing?(original)

        pattern = M1.operator(patternQ)
        template = Alloy.compile(Alloy.recognize(templateQ))
        Sensor::SingleTemplate.new(original, tspace, pattern, tgt, template)
      end

      matchpi %{[appearance (tspace_ @src_)]} do
        continue if recognizer.editing?(original)

        Appearance::Dependent.new(original, tspace, src)
      end

      matchpi %{[appearance tspace_ value_]} do
        continue if recognizer.editing?(original)

        Appearance::Standalone.new(original, tspace, value)
      end

      matchpi %{[resource queryQ_ _?]} do
        continue if recognizer.editing?(original)
        continue unless query = ResourceService.query?(queryQ)

        Resource.new(original, query)
      end

      matchpi %{[path (pathQ_ reading) _?]} do
        continue if recognizer.editing?(original)
        continue unless path = Rack.path?(pathQ)

        PathReading.new(original, path)
      end

      matchpi %{[path (pathQ_ report) _?]} do
        continue if recognizer.editing?(original)
        continue unless path = Rack.path?(pathQ)

        PathReport.new(original, path)
      end

      matchpi %{[path (. report) _?]} do
        continue if recognizer.editing?(original)

        CwdReport.new(original)
      end

      # status can be:
      #   - connecting
      #   - up
      #   - (dn _string)
      #   - executing
      matchpi %{[db (@stmt_ -> uriQ_string -> @response_) _?]}, uriQ: String do
        continue if recognizer.editing?(original)
        begin
          continue unless uri = URI.parse(uriQ)
        rescue URI::Error # No idea if it's raised by URI.parse . . .
          continue
        end

        Database.new(original, stmt, uri, response)
      end

      # Allow the circuit to use an errorless `dn` to disable the socket. Also
      # ignore clients that are currently down for other reasons.
      matchpi(
        %{[client [_ -> _ -> _] dn]},
        %{[client [_ -> _ -> _] (dn _string)]},
      ) do
        Inert.new(original)
      end

      matchpi %{[client (encoderQ_ -> transportQ_ -> decoderQ_ ⍊ policy: (%optional clog policyQ_)) _?]} do
        transport = Net::SocketClient.transport?(transportQ) ||
                    Net::HttpClient.transport?(transportQ)

        continue if transport.nil?
        continue unless encoder = Net::Format.encoder?(encoderQ)
        continue unless decoder = Net::Format.decoder?(decoderQ)
        continue unless policy = Net::Format.policy?(policyQ)

        case transport
        in Net::SocketClient::Transport
          Net::SocketClient.new(original, encoder, transport, decoder, policy)
        in Net::HttpClient::Transport
          Net::HttpClient.new(original, encoder, transport, decoder, policy)
        end
      end

      matchpi(
        %{[server (@_ _ dn) _*]},
        %{[server (@_ _ (dn _string)) _*]},
      ) do
        Inert.new(original)
      end

      matchpi %{[server (@pool_ specQ_ _?) template_*]} do
        continue unless spec = Net::Server.spec?(specQ)

        Net::Server.new(original, pool,
          spec.decoder,
          spec.transport,
          spec.encoder,
          template.as_d,
        )
      end

      otherwise do
        Inert.new(original)
      end
    end
  end

  struct EdgeTemplate
    alias Member = Optional | Required | TriState

    defrecord TriState, key : Term, edge : Term
    defrecord Optional, key : Term, edge : Term
    defrecord Required, key : Term, edge : Term

    include Indexable(Member)

    # :nodoc:
    def initialize(@members : Slice(Member))
    end

    def size : Int32
      @members.size
    end

    def unsafe_fetch(index : Int) : Member
      @members.unsafe_fetch(index)
    end

    def self.recognize(template : Term::Dict) : EdgeTemplate
      members = Pf::Kit.stack_array(Member, 8)

      template.items.each_with_index do |item, index|
        next unless Term.edge?(item)

        members << Required.new(Term.of(index), item)
      end

      template.each_entry(in: Term::Dict.pairspart) do |key, value|
        Term.case(value) do
          matchpi %{@_} do
            members << Optional.new(key, value)
          end

          matchpi %{(optional @edge_)} do
            members << TriState.new(key, edge)
          end

          otherwise { }
        end
      end

      new(members.to_unsafe_readonly_slice!)
    end

    alias SituatedMember = BareMember | MaybeMember | MissingMember

    defrecord BareMember, key : Term, place : Place::Any
    defrecord MaybeMember, key : Term, place : Place::Any
    defrecord MissingMember, key : Term, placeholder : Term? = nil, smart: true

    def self.situate?(hg : Hypergraph, addr : NodeAddr, template : EdgeTemplate) : Slice(SituatedMember)?
      situated = Pf::Kit.stack_array(SituatedMember, 8)

      template.each do |member|
        case member
        in Required
          break unless place = hg.occupied_place?(addr, member.edge)

          situated << BareMember.new(member.key, place)
        in Optional
          place = hg.place?(addr, member.edge)

          case place
          in Nil
            situated << MissingMember.new(member.key)
          in Place::Empty
            situated << BareMember.new(member.key, place)
          in Place::Occupied
            situated << BareMember.new(member.key, place)
          end
        in TriState
          place = hg.place?(addr, member.edge)

          case place
          in Nil
            # When @edge is missing, edge: none.
            situated << MissingMember.new(member.key, Term.of(:none))
          in Place::Empty
            # When @edge is empty, -edge.
            situated << MaybeMember.new(member.key, place)
          in Place::Occupied
            # When @edge is present, edge: (some _).
            situated << MaybeMember.new(member.key, place)
          end
        end
      end

      # Missing some required places.
      return unless situated.size == template.size

      situated.to_unsafe_readonly_slice!
    end

    def self.render(template : Term::Dict, situated : Slice(SituatedMember)) : Term::Dict
      template.transaction do |commit|
        situated.each do |member|
          case member
          in MissingMember
            placeholder = member.placeholder?
            commit.with(member.key, placeholder)
          in BareMember
            commit.with(member.key, member.place.value?)
          in MaybeMember
            case value = member.place.value?
            in Nil
              commit.without(member.key)
            in Term
              commit.with(member.key, {:some, value})
            end
          end
        end
      end
    end

    def self.writeback(hg : Hypergraph, situated : Slice(SituatedMember), reply : Term::Dict) : Txn
      Rack.txn(situated) do |member|
        case member
        in MissingMember
        in BareMember
          unless value = reply[member.key]?
            next member.place.write(Term.rep)
          end

          # Don't emit patches for things that did not change.
          next if value == member.place.value?

          member.place.write(Term.rep(value))
        in MaybeMember
          # When @edge should be empty, -edge.
          unless maybe = reply[member.key]?
            next member.place.write(Term.rep)
          end

          # When @edge should be full, edge: (some _).
          Term.matchpi?(maybe, %{(some value_)}) do
            # Don't emit patches for things that did not change.
            next if value == member.place.value?

            member.place.write(Term.rep(value))
          end
        end
      end
    end
  end

  MAX_STEP_DEPTH = 512u32

  private def gather!(level, hg : Hypergraph, node : IInert | IGnd, addr : NodeAddr, depth : UInt32) : Nil
  end

  private def gather!(level, hg : Hypergraph, node : Mixture | Scope, addr : NodeAddr, depth : UInt32) : Nil
    gather!(level, hg, node.successor, addr, depth)
  end

  private def gather!(level, hg : Hypergraph, node : Guard, addr : NodeAddr, depth : UInt32) : Nil
    summary = summarize(node)
    return unless summary.maxlevel >= depth
    return unless node.passable?(hg, addr)

    gather!(level, hg, node.successor, addr, depth)
  end

  private def gather!(level, hg : Hypergraph, node : ICircuit, addr : NodeAddr, depth : UInt32) : Nil
    if depth.zero?
      level << node
      return
    end

    summary = summarize(node)
    return unless summary.maxlevel >= depth

    node.fanout.each_node_with_key do |child, key|
      gather!(level, hg, child, addr.append(key), depth - 1)
    end
  end

  private def gather!(level, hg : Hypergraph, node : IGroup, addr : NodeAddr, depth : UInt32) : Nil
    summary = summarize(node)
    return unless summary.maxlevel >= depth

    node.fanout.each_node_with_key do |child, key|
      gather!(level, hg, child, addr.append(key), depth)
    end
  end

  private def gather!(level, root : ICircuit, depth : UInt32) : Nil
    hg = Hypergraph.new(root)
    addr = NodeAddr.empty
    gather!(level, hg, root, addr, depth)
  end

  defrecord AbsEdge, module : NodeAddr, id : Term

  # A *place* is an abstraction we invent here in Rack internals over cells. A place
  # is a cell-like thing. It can be empty or it can be occupied, just like a cell.
  # An occupied places has a value, `Occupied#value`. An empty place does not. Both
  # kinds of places allow you to `write` to them.
  #
  # Through this place abstraction we implement nodes such as `rack.part`, `rack.form`,
  # and `rack.changes`.
  module Place
    alias Any = Empty | Occupied
    alias Empty = EmptyCell | EmptyPart | EmptyOutletEntry
    alias Occupied = OccupiedCell | OccupiedPart | OccupiedOutletEntry | OccupiedForm

    alias Cell = EmptyCell | OccupiedCell
    alias Part = EmptyPart | OccupiedPart

    module WritableCell
      def write(mutation : PartMutation | CellMutation | PreparedCellMutation) : Txn
        value0 = value?
        value1 = mutation.rep.empty? ? nil : Term.collapse(mutation.rep)

        Rack.txn(
          MutationTable.assoc(@addr, mutation),
          Rack.txn(@changes) { |node| Changes.log(node, before: value0, after: value1) },
        )
      end

      def write(mutation : ParityPendingMutation) : Txn
        MutationTable.assoc(@addr, mutation)
      end

      def write(rep : Term::Rep) : Txn
        write(PreparedCellMutation.new(rep, @original))
      end
    end

    module WritablePart
      def write(mutation : ParityPendingMutation) : Txn
        @upstream.write(mutation)
      end

      def write(mutation : CellMutation | PartMutation) : Txn
        # NOTE: We're interested in the value *before* decorate().
        value0 = value?
        value1 = mutation.rep.empty? ? nil : Term.collapse(mutation.rep)

        rep = @decorate.call(mutation.rep)

        Rack.txn(
          @upstream.write(PartMutation.new(rep)),
          Rack.txn(@changes) { |node| Changes.log(node, before: value0, after: value1) },
        )
      end

      def write(rep : Term::Rep) : Txn
        write(CellMutation.new(rep))
      end
    end

    module WritableOutletEntry
      abstract def value? : Term?

      def write(mutation : ParityPendingMutation) : Txn
        MutationTable.assoc(@addr, mutation)
      end

      def write(mutation : PartMutation | CellMutation) : Txn
        if @outlet.readonly
          return TxnCancel.new
        end

        value0 = value?
        unless mutation.rep.empty?
          value1 = Term.collapse(mutation.rep)
        end
        # value1 : Term?

        schedule = NodeAddrRouter::Builder(Term?).new
        schedule[@outlet.addr] = Term.morph(@outlet.original, {2, value1})

        Rack.txn(
          Rack.txn(@changes) { |node| Changes.log(node, before: value0, after: value1) },
          MutationTable.assoc(@addr, NodeMutation.new(Rack.apply(@form, schedule.router))),
        )
      end

      def write(rep : Term::Rep)
        write(CellMutation.new(rep))
      end
    end

    struct EmptyCell
      include WritableCell

      getter addr : NodeAddr
      getter changes : Slice(NodeRef(Changes))

      def initialize(@addr, @original : Term, @changes)
      end

      def value? : Term?
      end
    end

    struct OccupiedCell
      include WritableCell

      getter addr : NodeAddr
      getter value : Term
      getter changes : Slice(NodeRef(Changes))

      def initialize(@addr, @original : Term, @value, @changes)
      end

      def value? : Term?
        @value
      end
    end

    class EmptyPart
      include WritablePart

      # :nodoc:
      def initialize(@upstream : Any, @changes : Slice(NodeRef(Changes)), @decorate : Term::Rep -> Term::Rep)
      end

      def value? : Term?
      end
    end

    class OccupiedPart
      include WritablePart

      getter value : Term

      # :nodoc:
      def initialize(@upstream : Any, @value, @changes : Slice(NodeRef(Changes)), @decorate : Term::Rep -> Term::Rep)
      end

      def value? : Term?
        value
      end
    end

    struct EmptyOutletEntry
      include WritableOutletEntry

      # :nodoc:
      def initialize(
        @addr : NodeAddr,
        @outlet : Form::OutletEntry,
        @form : Form,
        @changes : Slice(NodeRef(Changes)),
      )
      end

      def value? : Term?
      end
    end

    struct OccupiedOutletEntry
      include WritableOutletEntry

      getter value : Term

      # :nodoc:
      def initialize(
        @addr : NodeAddr,
        @outlet : Form::OutletEntry,
        @value : Term,
        @form : Form,
        @changes : Slice(NodeRef(Changes)),
      )
      end

      def value? : Term?
        value
      end
    end

    struct OccupiedForm
      getter value : Term

      # :nodoc:
      def initialize(
        @addr : NodeAddr,
        @entries : Slice(Form::Entry),
        @form : Form,
        @changes : Slice(NodeRef(Changes)),
      )
        # Turn the entries into a dict.
        row = Term::Dict.build do |commit|
          @entries.each do |entry|
            case entry
            in Form::OutletEntry
              commit << entry.value # can be nil, in which case nothing is appended
            in Form::FieldEntry
              commit.with(entry.key, entry.value) # value can be nil, in which case nothing is added
            end
          end
        end

        @value = Term.of(row)
      end

      def value? : Term?
        value
      end

      def write(rep : Term::Rep) : Txn
        write(CellMutation.new(rep))
      end

      def write(mutation : ParityPendingMutation) : Txn
        MutationTable.assoc(@addr, mutation)
      end

      def write(mutation : PartMutation | CellMutation) : Txn
        rep = mutation.rep

        # Figure out what changed.
        unless changes = Term.diff?(@value, Term.collapse(rep), depth_limit: 1u32)
          return TxnCancel.new
        end

        # Build a schedule.
        schedule = NodeAddrRouter::Builder(Term?).new
        accepted = true

        changes.each do |action|
          assert action.prefix.empty?

          entry_index = @entries.index do |candidate|
            next unless candidate.key == Term.of(action.key)
            next if action.is_a?(Term::Diff::InsertItem) && candidate.readonly

            case candidate
            in Form::OutletEntry
              # Ignore outlet entries without a value unless we're inserting
              # something at this key.
              action.is_a?(Term::Diff::InsertItem) || !candidate.value.nil?
            in Form::FieldEntry
              true # hit
            end
          end

          if entry_index.nil?
            accepted = false
            break
          end

          entry = @entries[entry_index]

          pass do
            next unless action.is_a?(Term::Diff::InsertItem)
            next unless entry.is_a?(Form::OutletEntry) && entry.value

            needle = nil

            (0...entry_index).reverse_each do |candidate_index|
              candidate = @entries[candidate_index]
              break unless candidate.is_a?(Form::OutletEntry)
              break unless candidate.value.nil? # we want an empty outlet
              next if candidate.readonly        # we want a writable one

              needle = candidate
              break
            end

            if needle.nil?
              accepted = false
              next
            end

            entry = needle
          end
          break unless accepted

          if entry.readonly
            accepted = false
            break
          end

          case action
          in Term::Diff::WithItem, Term::Diff::InsertItem
            schedule[entry.addr] = Term.morph(entry.original, {2, action.item})
          in Term::Diff::WithPair
            schedule[entry.addr] = Term.morph(entry.original, {2, action.value})
          in Term::Diff::DeleteItem, Term::Diff::WithoutPair
            schedule[entry.addr] = Term.morph(entry.original, {2, nil})
          end
        end

        unless accepted
          return TxnCancel.new
        end

        value0 = value?
        value1 = rep.empty? ? nil : Term.collapse(rep)

        # Deliver changes to entries of the form. The result is a term -- the new value
        # for the form, which we propose in the patch.
        Rack.txn(
          Rack.txn(@changes) { |node| Changes.log(node, before: value0, after: value1) },
          MutationTable.assoc(@addr, NodeMutation.new(Rack.apply(@form, schedule.router))),
        )
      end
    end
  end

  defrecord NodeRef(T), addr : NodeAddr, node : T do
    {% unless T < IGnd %}
      {% T.raise "expected an IGnd includer" %}
    {% end %}
  end

  struct Hypergraph
    getter root : ICircuit

    def initialize(@id : UInt64, @root : ICircuit)
    end

    @@seq = Atomic(UInt64).new(0u64)

    def self.new(root : ICircuit)
      id = @@seq.add(1, :relaxed)
      new(id, root)
    end

    def same?(other : Hypergraph) : Bool
      @id == other.@id
    end

    def_equals_and_hash @id

    def resolve(addr : NodeAddr, edge : Term) : AbsEdge
      node = @root
      scopes = Pf::Kit.stack_array({Int32, NodeScope}, 8)

      addr.each_with_index do |key, key_index|
        loop do
          case node
          in IInert, IGnd
            raise KeyError.new
          in Mixture
            node = node.successor
            next
          in Scope
            scopes << {key_index, node.scope}
            node = node.successor
            next
          in Guard
            node = node.successor
            next
          in IParent
            # NOTE: Circuits must surround themselves with scopes to seal themselves off
            # from the outside world completely. Otherwise, two circuits with the same
            # level would be able to communicate, and that would go against our semantics.
            #
            #   ;; Must NOT work!
            #   (circuit @0 (cell @x 100))
            #   (circuit @1 (cell @y))
            #   (circuit @2 (feed @x @y))
            #
            if node.is_a?(ICircuit)
              scopes << {key_index, ScopeClosedExcept.new(Term[])}
            end

            assert key >= node.fanout.begin

            index = key - node.fanout.begin
            unless 0 <= index < node.fanout.size
              raise KeyError.new
            end

            node = node.fanout.unsafe_fetch(index)
          end

          break
        end
      end

      # NOTE: Below, we use `trim(key_index)` instead of `trim(key_index + 1)`
      # because ScopeNodes themselves do not have an address -- they are "virtual"
      # nodes. So if we use `key_index + 1` for the "module" of the edge, that'd
      # mean the ScopeNode's *child* is the module -- which is incorrect! Instead,
      # we use simply `key_index`, which refers to the parent of the scope node.

      scopes.reverse_each do |key_index, scope|
        case scope
        in ScopeOpenExcept
          if edge.in?(scope.edges)
            # In Rack:
            #
            #  (locals (⏏@dst⏏) ;; @dst found, so it's a local!
            #    (feed @src ⏏@dst⏏)
            return AbsEdge.new(addr.trim(key_index), edge)
          end
          # Continue climbing. This edge falls into "open", thus outer-scoped,
          # not "except" and thus inner-scoped.
          #
          # In Rack:
          #  (locals (@dst) ;; <<- @src NOT found, so it's outerly-scoped.
          #    (feed ⏏@src⏏ @dst)
        in ScopeClosedExcept
          unless exterior = scope.bindings[edge]?
            # In Rack:
            #  (module {@x: @y} ;; <<- no @a, so it's a local!
            #    (feed ⏏@a⏏ @x)
            return AbsEdge.new(addr.trim(key_index), edge)
          end

          # In Rack:
          #  (module {⏏@x⏏: @y} ;; @x found, its *exterior* is the outerly-scoped @y.
          #    (feed @a ⏏@x⏏)
          edge = exterior
        end
      end

      AbsEdge.new(NodeAddr.empty, edge)
    end

    def single?(cls : T.class, connected_to edge : AbsEdge) : NodeRef(T)? forall T
      refs = Pf::Kit.stack_array(NodeRef(T), 4)
      each(cls, edge) { |ref| refs << ref }
      refs.single?
    end

    private def places(addr : NodeAddr, edge : Term, seen : Set(NodeAddr)) : Slice(Place::Any)
      abs_edge = resolve(addr, edge)

      pool = Pf::Kit.stack_array(NodeRef(Cell) | NodeRef(Outlet) | NodeRef(Field) | NodeRef(Part), 4)
      places = Pf::Kit.stack_array(Place::Any, 4)

      each(Cell, connected_to: abs_edge) do |candidate|
        # Cells have just one edge so no worries here.
        pool << candidate
      end

      each(Outlet, connected_to: abs_edge) do |candidate|
        # Outlets have just one edge so no worries here.
        pool << candidate
      end

      each(Field, connected_to: abs_edge) do |candidate|
        # Fields have just one edge so no worries here.
        pool << candidate
      end

      each(Part, connected_to: abs_edge) do |candidate|
        abs_dst = resolve(candidate.addr, candidate.node.dst)
        # Parts have two edges:
        #
        #   (part (@src @dst) ...)
        #               ----
        #
        # ... so we must verify which one we've actually hit. It must be @dst.
        next unless abs_edge == abs_dst

        pool << candidate
      end

      each(Alias, connected_to: abs_edge) do |candidate|
        node = candidate.node

        # Aliases, too, have two (or more) edges:
        #
        #   (alias @src @tgt)
        #               ----
        #
        # We must verify we hit @tgt.
        abs_tgt = resolve(candidate.addr, node.tgt)
        next unless abs_edge == abs_tgt
        next unless seen.add?(candidate.addr)
        next if node.inhibitors.any? { |inhibitor| !!occupied_place?(candidate.addr, inhibitor) }

        case src = node.src
        in Alias::DirectSrc
          next unless upstream = places(candidate.addr, src.edge, seen).single?
        in Alias::SomeSrc
          next unless upstream = places(candidate.addr, src.edge, seen).single?.as?(Place::Occupied)
        end
        places << upstream
      end

      # Collect changes nodes so that the resulting Place can refer to them.
      changes_pool = Pf::Kit.stack_array(NodeRef(Changes), 4)
      each(Changes, connected_to: abs_edge) do |node|
        changes_pool << node
      end
      changes = changes_pool.to_unsafe_readonly_slice!

      # Process forms on the edge (if any).
      each(FormLeaf, connected_to: abs_edge) do |leaf|
        form = leaf.node.form

        # Collect entries of the form, such as `rack.field` and `rack.outline`.
        entries = Pf::Kit.stack_array(Form::Entry, 8)
        Form.scan(form) do |entry|
          entries << entry
        end

        added = false
        pass do
          next if form.uniform
          next unless outlet = entries.single?.as?(Form::OutletEntry)

          case value = outlet.value
          in Nil
            places << Place::EmptyOutletEntry.new(leaf.addr, outlet, form, changes)
          in Term
            places << Place::OccupiedOutletEntry.new(leaf.addr, outlet, value, form, changes)
          end
          added = true
        end

        next if added

        places << Place::OccupiedForm.new(leaf.addr, entries.to_unsafe_readonly_slice!, form, changes)
      end

      pool.each do |member|
        case node = member.node
        when Cell::Empty, Outlet::Empty, Field::Empty
          places << Place::EmptyCell.new(member.addr, node.original, changes)
        when Cell::Occupied, Outlet::Occupied, Field::Occupied
          places << Place::OccupiedCell.new(member.addr, node.original, node.value, changes)
        when Part
          next unless seen.add?(member.addr) # cycle
          next unless upstream = place?(member.addr, node.src, seen)
          next unless upstream.is_a?(Place::Occupied)
          next unless place = part_place?(node, upstream, changes)

          places << place
        end
      end

      places.to_unsafe_readonly_slice!
    end

    private def part_place?(node : Part::Backmap, upstream : Place::Occupied, changes : Slice(NodeRef(Changes)))
      env_trace_lists = node.matches_and_traces(upstream.value)
      return if env_trace_lists.empty?

      value = pass do
        # If there's more than one match, we can make a write-only cell. We can't
        # make a readable cell because we're unsure about what they would like
        # to read. For example:
        #
        #   (cell @root (1 2 3 4 5))
        #   (part (@root @n) ⟨±n⟩°)
        #
        # Here, @n is write-only and will set all numbers.
        next unless env_trace_list = env_trace_lists.single?

        env, _ = env_trace_list
        env[node.capture]?
      end

      decorate = decoratef(node, upstream, value, env_trace_lists)

      # Note how absence of value isn't thatgreat of a deal. Consider
      #
      #   (cell @D {})
      #   (cell @x 100)
      #   (part (@D @y) {¦ -y_})
      #   (feed @x @y)
      #
      # Here, even though there's no capture named `y`, we should still have a place
      # for it, so that the circuit can evolve like so:
      #
      #   (cell @D {y: 100})
      #   (cell @x)
      #   (part (@D @y) {¦ -y_})
      #   (feed @x @y)
      if value.nil?
        return Place::EmptyPart.new(upstream, changes, decorate)
      end

      Place::OccupiedPart.new(upstream, value, changes, decorate)
    end

    private def part_place?(node : Part::Backsys, upstream : Place::Occupied, changes : Slice(NodeRef(Changes)))
      query = Term.of(Term[].with(node.whole, upstream.value))
      reply = M1.backmap(node.backsys, query)
      return unless reply = reply.as_d?

      value = reply[node.capture]?
      decorate = decoratef(node, upstream, value)

      if value.nil?
        return Place::EmptyPart.new(upstream, changes, decorate)
      end

      Place::OccupiedPart.new(upstream, value, changes, decorate)
    end

    private def decoratef(node : Part::Backmap, upstream : Place::Occupied, input : Term?, env_trace_lists : M1::EnvTraceList)
      ->(rep : Term::Rep) do
        if input == rep.single? # Unchanged
          return Term.rep(upstream.value)
        end

        backspec = pass do
          # Having an empty rep should remove `1`:
          #
          #   (cell @root (+ 1 2))
          #   (part (@root @a) (+ a_ _))
          #   (discard @a)
          #
          # like so:
          #
          #   (cell @root (+ 2))
          unless goal = rep.single?
            next Term[].with({node.capture}, rep)
          end

          if goal.type.dict? || goal.type.symbol?
            Term[].with(node.capture, {:"^verbatim", goal})
          else
            # Do not waste time doing ^verbatim stuff on terms that cannot cause
            # us trouble: booleans, numbers, etc.
            Term[].with(node.capture, goal)
          end
        end

        backmap = {env_trace_lists, backspec}
        M1.backmapR({backmap}, upstream.value)
      end
    end

    private def decoratef(node : Part::Backsys, upstream : Place::Occupied, input : Term?)
      ->(rep : Term::Rep) do
        if input == rep.single? # Unchanged
          return Term.rep(upstream.value)
        end

        query = Term.of(Term[]
          .with(node.whole, upstream.value)
          .with(node.capture, Term.collapse(rep))
        )
        reply = M1.backmap(node.backsys, query)

        if reply = reply.as_d?
          successor = reply[node.whole]?
          successor ? Term.rep(successor) : Term.rep
        else
          Term.rep(upstream.value)
        end
      end
    end

    private def place?(addr : NodeAddr, edge : Term, seen : Set(NodeAddr)) : Place::Any?
      places(addr, edge, seen).single?
    end

    def place?(addr : NodeAddr, edge : Term) : Place::Any?
      seen = Set(NodeAddr).new
      place?(addr, edge, seen)
    end

    def places(addr : NodeAddr, edge : Term) : Slice(Place::Any)
      seen = Set(NodeAddr).new
      places(addr, edge, seen)
    end

    def empty_place?(addr : NodeAddr, edge : Term) : Place::Empty?
      place?(addr, edge).as?(Place::Empty)
    end

    def occupied_place?(addr : NodeAddr, edge : Term) : Place::Occupied?
      place?(addr, edge).as?(Place::Occupied)
    end

    def occupied_places(addr : NodeAddr, edge : Term) : Slice(Place::Occupied)
      places(addr, edge).to_compact_readonly_slice { |place| place.as?(Place::Occupied) }
    end

    def each(cls : T.class, &fn : NodeRef(T) ->) forall T
      scan(NodeAddr.empty, @root, fn)
    end

    def each(cls : T.class, connected_to edge : AbsEdge, &fn : NodeRef(T) ->) : Nil forall T
      ceiling = Hypergraph.descend(@root, edge.module)
      assert ceiling.is_a?(Scope) || ceiling.is_a?(ICircuit)

      case ceiling
      in ICircuit
        scan_scope(edge.module, edge.id, ceiling, fn)
      in Scope
        # Conduct search starting from the edge module's successor. We must start
        # from the successor; otherwise, our lookups that are meant for the interior
        # of the module, will hit the module's very boundary, possibly being "deflected"
        # by the module.
        scan_scope(edge.module, edge.id, ceiling.successor, fn)
      end
    end

    # :nodoc:
    def scan(addr : NodeAddr, node : IInert, fn) : Nil
    end

    # :nodoc:
    def scan(addr : NodeAddr, node : IGnd, fn : NodeRef(T) ->) : Nil forall T
      return unless node.is_a?(T)

      fn.call(NodeRef(T).new(addr, node))
    end

    # :nodoc:
    def scan(addr : NodeAddr, node : Mixture | Scope, fn) : Nil
      scan(addr, node.successor, fn)
    end

    # :nodoc:
    def scan(addr : NodeAddr, node : Guard, fn : NodeRef(T) ->) : Nil forall T
      summary = Rack.summarize(node)
      return unless summary.includes?(T)
      return unless node.passable?(self, addr)

      scan(addr, node.successor, fn)
    end

    # :nodoc:
    def scan(addr : NodeAddr, node : IParent, fn : NodeRef(T) ->) : Nil forall T
      if node.is_a?(ICircuit)
        scan(addr, node.leaf, fn)
      end

      # NOTE: We're using fanout.summary because it's already computed and in memory;
      # the machine shouldn't have to copy, do register shuffling, etc. More idiomatically,
      # we'd like `summarize(node).includes?(...)` here.
      return unless node.fanout.summary.includes?(T)

      node.fanout.each_node_with_key do |child, key|
        scan(addr.append(key), child, fn)
      end
    end

    # :nodoc:
    def scan_scope(addr : NodeAddr, edge : Term, node : IInert, fn) : Nil
    end

    # :nodoc:
    def scan_scope(addr : NodeAddr, edge : Term, node : IGnd, fn : NodeRef(T) ->) : Nil forall T
      return unless node.is_a?(T)

      found = false
      node.each_edge do |candidate|
        next unless candidate == edge
        found = true
        break
      end

      return unless found

      fn.call(NodeRef(T).new(addr, node))
    end

    # :nodoc:
    def scan_scope(addr : NodeAddr, edge : Term, node : Mixture, fn) : Nil
      scan_scope(addr, edge, node.successor, fn)
    end

    # :nodoc:
    def scan_scope(addr : NodeAddr, edge : Term, node : Scope, fn) : Nil
      case scope = node.scope
      in ScopeOpenExcept
        return if edge.in?(scope.edges)

        scan_scope(addr, edge, node.successor, fn)
      in ScopeClosedExcept
        translation = scope.bindings.ee.find { |interior, exterior| edge == exterior }
        return unless translation

        interior, _ = translation
        scan_scope(addr, interior, node.successor, fn)
      end
    end

    # :nodoc:
    def scan_scope(addr : NodeAddr, edge : Term, node : IParent, fn : NodeRef(T) ->) : Nil forall T
      if node.is_a?(ICircuit)
        scan_scope(addr, edge, node.leaf, fn)
      end

      # NOTE: We're using fanout.summary because it's already computed and in memory;
      # the machine shouldn't have to copy, do register shuffling, etc. More idiomatically,
      # we'd like `summarize(node).probably_includes?(...)` here.
      return unless node.fanout.summary.probably_includes?(T, edge)

      node.fanout.each_node_with_key do |child, key|
        scan_scope(addr.append(key), edge, child, fn)
      end
    end

    # :nodoc:
    def scan_scope(addr : NodeAddr, edge : Term, node : Guard, fn : NodeRef(T) ->) : Nil forall T
      summary = Rack.summarize(node)
      return unless summary.probably_includes?(T, edge)
      return unless node.passable?(self, addr)

      scan_scope(addr, edge, node.successor, fn)
    end
  end

  struct Hypergraph
    def self.descend?(node : Node, addr : NodeAddr) : Node?
      addr.each do |index|
        loop do
          case node
          in IInert, IGnd
            return
          in Mixture, Scope, Guard
            node = node.successor
          in IParent
            offset = node.fanout.begin
            assert index >= offset
            node = node.fanout[index - offset]
            break
          end
        end
      end

      node
    end

    def self.descend(node : Node, addr : NodeAddr) : Node
      descend?(node, addr) || raise KeyError.new
    end

    # Descends down to the ground node at *addr*. Raises `KeyError` if that
    # is impossible.
    def self.descend_gnd(node : Node, addr : NodeAddr) : IGnd
      addr.each do |index|
        loop do
          case node
          in IInert, IGnd
            raise KeyError.new
          in Mixture, Scope, Guard
            node = node.successor
          in IParent
            offset = node.fanout.begin
            assert index >= offset
            node = node.fanout[index - offset]
            break
          end
        end
      end

      loop do
        case node
        in IInert, IParent
          raise KeyError.new
        in IGnd
          return node
        in Mixture, Scope, Guard
          node = node.successor
        end
      end

      unreachable
    end
  end

  def apply(node : IInert | IGnd, router : NodeAddrRouter) : Term
    router.value? || node.original
  end

  def apply(node : Mixture, router : NodeAddrRouter) : Term
    successor = apply(node.successor, router)
    successor == node.successor.original ? node.original : node.fold.call(successor)
  end

  def apply(node : Scope | Guard, router : NodeAddrRouter) : Term
    apply(node.successor, router)
  end

  def apply(node : ICircuit, router : NodeAddrRouter) : Term
    if router.has_value?
      apply(node.leaf, router)
    else
      apply_parent(node, router)
    end
  end

  def apply(node : IGroup, router : NodeAddrRouter) : Term
    result = apply_parent(node, router)

    # If there's no parent replacement, we're fine.
    unless rep = router.value?
      return result
    end

    # If there's a parent replacement, we have to merge it with the replacement(s)
    # possibly made in *result*. We use the diff algorithm for that, with max depth = 1.
    # We prefer the parent replacement in case of conflicts/failure to diff.

    p = Term.diff?(node.original, rep, depth_limit: 1u32)
    q = Term.diff?(node.original, result, depth_limit: 1u32)

    if p.nil? || q.nil?
      return rep # Prefer parent replacement.
    end

    unless Term::Diff.compatible?(p, q)
      return rep
    end

    mutation = Term::Diff::Mutation.new
    p.each { |action| mutation << action }
    q.each { |action| mutation << action }

    Term.of(mutation.apply(node.original_dict))
  end

  private def apply_parent(node : IParent, router : NodeAddrRouter) : Term
    unless router.has_children?
      return node.original
    end

    result = node.original_dict.transaction do |commit|
      node.fanout.each_node_with_key do |child, key|
        next unless successor = router.cd?(key)

        commit.with(key, apply(child, successor))
      end
    end

    Term.of(result)
  end

  def broadcast(changes : Deque, node : IInert | IGnd, depth : UInt32) : Term
    node.original
  end

  def broadcast(changes : Deque, node : Mixture, depth : UInt32) : Term
    result = broadcast(changes, node.successor, depth)

    # Save on a call to the fold function.
    if node.original == result
      return node.original
    end

    node.fold.call(result)
  end

  def broadcast(changes : Deque, node : Scope | Guard, depth : UInt32) : Term
    broadcast(changes, node.successor, depth)
  end

  def broadcast(changes : Deque, node : ICircuit, depth : UInt32) : Term
    # If there are no changes left, we can safely unwind and ignore the rest of nodes.
    if changes.empty?
      return node.original
    end

    if depth > 0
      return broadcast_parent(changes, node, depth - 1)
    end
    # depth = 0

    receiver, desired = changes.first

    unless node.same?(receiver)
      return node.original
    end

    _ = changes.shift
    desired
  end

  def broadcast(changes : Deque, node : IParent, depth : UInt32) : Term
    broadcast_parent(changes, node, depth)
  end

  private def broadcast_parent(changes : Deque, node : IParent, depth : UInt32) : Term
    # If there are no changes left, we can safely unwind and ignore the rest of nodes.
    if changes.empty?
      return node.original
    end

    summary = Rack.summarize(node)

    # Maxlevel is never 0. It is at least one. More than one if there are subcircuits.
    # We need to simulate subcircuits only if there are subcircuits!
    if summary.maxlevel < depth
      return node.original
    end

    result = node.original_dict.transaction do |commit|
      node.fanout.each_node_with_key do |child, key|
        commit.with(key, broadcast(changes, child, depth))
      end
    end

    Term.of(result)
  end

  private def nested_seal(node : Node) : Node
    case node
    in IInert, IGnd
      node
    in Mixture, Scope, Guard
      node.map { |successor| nested_seal(successor) }
    in ICircuit
      node.leaf
    in IGroup
      summary = summarize(node)
      summary.maxlevel > 0 ? node.map { |child| nested_seal(child) }.as(IGroup) : node
    end
  end

  # Replaces subcircuits of *circuit* with their corresponding leaf nodes (`ICircuit#leaf`).
  def seal(circuit : ICircuit) : ICircuit
    summary = summarize(circuit)
    # Since *circuit* is an ICircuit, the resulting maxlevel is at least 1.
    summary.maxlevel > 1 ? circuit.map { |child| nested_seal(child) }.as(ICircuit) : circuit
  end

  # Maintains relations across spots in the circuit.
  def repair(hg : Hypergraph, txns : Array(Txn)) : Nil
    hg.each(Manipulable) do |manipulable|
      next unless target = hg.occupied_place?(manipulable.addr, manipulable.node.edge)
      next unless env = M1.match?(Term[], manipulable.node.selector, target.value)
      next unless entry = env.ee.first?
      key, value = entry

      backspec = Term[].with(key, {:"^verbatim", value})
      backmap = {manipulable.node.env_trace_lists, backspec}
      rep = M1.backmapR({backmap}, manipulable.node.operand)
      txns << txn(manipulable, {2, Term.collapse(rep)})
    end

    hg.each(Supervisor) do |supervisor|
      Supervisor.repair(hg, txns, supervisor)
    end
  end

  alias ParserTaskBoard = TaskBoard(BlockingSignal, Parser::Task, Parser::Result)
  alias ParserAccess = TaskBoard::Access(BlockingSignal, Parser::Task, Parser::Result)

  alias RewriterTaskBoard = TaskBoard(BlockingSignal, Rewriter::Task, Rewriter::Result)
  alias RewriterAccess = TaskBoard::Access(BlockingSignal, Rewriter::Task, Rewriter::Result)

  class Context
    property? last_tstep_root : Root | Inert?

    def initialize(signal : BlockingSignal)
      @wg = WaitGroup.new

      @parser_tasks = ParserTaskBoard.new(@wg, signal) { |task, ping| Parser.execute(task, ping) }
      @rewriter_tasks = RewriterTaskBoard.new(@wg, signal) { |task, ping| Rewriter.execute(task, ping) }

      @time_origin = Time.instant
      @time_checkpoint = Time::Span.zero
      @time_periods = Set(Time::Span).new
      @time_deadlines = Set(Time::Span).new

      @worldboard = Worldboard.new(signal)
    end

    # Returns `true` if there are pending background or future tasks, or any
    # other sort of business. Quiescence cannot be reached while the context
    # is pending.
    def pending? : Bool
      {@parser_tasks, @rewriter_tasks, @worldboard}.any?(&.pending?)
    end

    def deadline? : Time::Instant?
      deadlines = Pf::Kit.stack_array(Time::Instant)

      now = Time.instant
      elapsed = now - @time_origin

      period_deadline = @time_periods.min_of? do |period|
        if period.zero?
          now
        else
          n = (elapsed / period).floor.to_i64 + 1
          @time_origin + period * n
        end
      end
      deadlines << period_deadline if period_deadline

      t_deadline = @time_deadlines.min_of? do |deadline|
        @time_origin + deadline
      end
      deadlines << t_deadline if t_deadline

      wb_deadline = @worldboard.deadline?
      deadlines << wb_deadline if wb_deadline

      deadlines.min?
    end

    # Blocks until all subordinate background tasks / workers and so on terminate.
    def shutdown : Nil
      @wg.wait
      @worldboard.shutdown
    end

    # :nodoc:
    def epoch(&)
      @parser_tasks.step do |parser_access|
        @rewriter_tasks.step do |rewriter_access|
          @time_periods.clear
          @time_deadlines.clear

          @worldboard.step do |worldboard|
            time_now = Time.instant - @time_origin
            begin
              yield ContextEpoch.new(parser_access, rewriter_access, @time_checkpoint, time_now, @time_periods, @time_deadlines, worldboard)
            ensure
              @time_checkpoint = time_now
            end
          end
        end
      end
    end
  end

  defrecord ContextEpoch,
    parser_access : ParserAccess,
    rewriter_access : RewriterAccess,
    time_checkpoint : Time::Span,
    time_now : Time::Span,
    time_periods : Set(Time::Span),
    time_deadlines : Set(Time::Span),
    worldboard : Worldboard::Access

  alias Advance = ContextEpoch, Hypergraph, Array(Txn) ->

  def advance : Advance
    ->(epoch : Rack::ContextEpoch, hg : Hypergraph, txns : Array(Txn)) do
      advance(epoch, hg, txns)
    end
  end

  # Runs the main symbolic physics pass.
  def advance(epoch : ContextEpoch, hg : Hypergraph, txns : Array(Txn)) : Nil
    hg.each(Feed::Transfer) do |feed|
      next if feed.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(feed.addr, inhibitor.edge) }
      next unless took = Feed.take?(hg, feed.addr, feed.node.src)
      next unless placed = Feed.put?(hg, feed.addr, feed.node.dst, took.value)

      txns << txn(took.patch.call, placed.patch)
    end

    hg.each(Feed::Broadcast) do |feed|
      next if feed.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(feed.addr, inhibitor.edge) }
      next unless took = Feed.take?(hg, feed.addr, feed.node.src)

      placed = Pf::Kit.stack_array(Feed::PutResult, 4)
      feed.node.dsts.each do |dst|
        break unless result = Feed.put?(hg, feed.addr, dst, took.value)
        placed << result
      end
      next unless placed.size == feed.node.dsts.size # some destinations failed

      txns << txn(took.patch.call, txn(placed, &.patch))
    end

    hg.each(Feed::Distribute) do |feed|
      next if feed.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(feed.addr, inhibitor.edge) }
      next unless took = Feed.take?(hg, feed.addr, feed.node.src)
      next unless dict = took.value.as_d?
      next unless dict.itemsize == feed.node.dsts.size

      placed = Pf::Kit.stack_array(Feed::PutResult, 4)
      dict.items.zip(feed.node.dsts) do |item, dst|
        break unless result = Feed.put?(hg, feed.addr, dst, item)
        placed << result
      end
      next unless placed.size == feed.node.dsts.size # some destinations failed

      txns << txn(took.patch.call, txn(placed, &.patch))
    end

    hg.each(Feed::Aggregate) do |feed|
      next if feed.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(feed.addr, inhibitor.edge) }

      took = Pf::Kit.stack_array(Feed::TakeResult, 4)
      feed.node.srcs.each do |src|
        break unless result = Feed.take?(hg, feed.addr, src)
        took << result
      end
      next unless took.size == feed.node.srcs.size # some sources missing

      row = Term::Dict.build do |commit|
        commit.concat(took, &.value)
      end

      next unless placed = Feed.put?(hg, feed.addr, feed.node.dst, Term.of(row))

      txns << txn(txn(took, &.patch.call), placed.patch)
    end

    hg.each(Feed::ParallelTransfer) do |feed|
      assert feed.node.srcs.size == feed.node.dsts.size

      next if feed.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(feed.addr, inhibitor.edge) }

      took = Pf::Kit.stack_array(Feed::TakeResult, 4)
      feed.node.srcs.each do |src|
        break unless result = Feed.take?(hg, feed.addr, src)
        took << result
      end
      next unless took.size == feed.node.srcs.size # some sources missing

      placed = Pf::Kit.stack_array(Feed::PutResult, 4)
      took.zip(feed.node.dsts) do |src, dst|
        break unless result = Feed.put?(hg, feed.addr, dst, src.value)
        placed << result
      end
      next unless placed.size == feed.node.dsts.size # some destinations failed

      txns << txn(txn(took, &.patch.call), txn(placed, &.patch))
    end

    hg.each(Discard::Unconditional) do |discard|
      targets = hg.places(discard.addr, discard.node.edge)
      next if targets.empty?

      txns << txn(targets, &.write(Term.rep))
    end

    hg.each(Discard::Conditional) do |discard|
      targets = hg.occupied_places(discard.addr, discard.node.edge)
      next if targets.empty?

      txns << txn(targets) do |target|
        next unless M1.probe?(Term[], discard.node.pattern, target.value)

        target.write(Term.rep)
      end
    end

    hg.each(Reading) do |reading|
      next unless target = hg.place?(reading.addr, reading.node.edge)

      case target
      when Place::Empty
        txns << txn(reading, {2, nil})
      when Place::Occupied
        txns << txn(reading, {2, target.value})
      end
    end

    hg.each(Transfer::One) do |transfer|
      next unless src = hg.occupied_place?(transfer.addr, transfer.node.src)
      next unless env = M1.match?(Term[], transfer.node.pattern, src.value)
      next unless dst = hg.empty_place?(transfer.addr, transfer.node.dst)

      instance_rep = Alloy.render_rep(transfer.node.template, locals: env)
      txns << txn(src.write(Term.rep), dst.write(instance_rep))
    end

    hg.each(Transfer::Many) do |transfer|
      next if transfer.node.inhibitors.any? { |inhibitor| !!hg.occupied_place?(transfer.addr, inhibitor) }

      srcs = Pf::Kit.stack_array(Place::Occupied, 8)

      transfer.node.srcs.each do |src_edge|
        break unless src = hg.occupied_place?(transfer.addr, src_edge)

        srcs << src
      end

      # Not all source cells were found, abort.
      next unless srcs.size == transfer.node.srcs.size

      row = Term::Dict.build do |commit|
        commit.concat(srcs, &.value)
      end

      next unless env = M1.match?(Term[], transfer.node.pattern, Term.of(row))
      next unless dst = hg.empty_place?(transfer.addr, transfer.node.dst)

      instance_rep = Alloy.render_rep(transfer.node.template, locals: env)
      txns << txn(txn(srcs, &.write(Term.rep)), dst.write(instance_rep))
    end

    hg.each(View::One) do |view|
      next unless dst = hg.place?(view.addr, view.node.dst)

      # If the source cell is missing or empty, clear the destination cell.
      unless src = hg.occupied_place?(view.addr, view.node.src)
        txns << dst.write(Term.rep)
        next
      end

      if dst.is_a?(Place::Occupied)
        digest = Term.digest(src.value, dst.value)
        next if view.node.nop.get?(digest) # unchanged
      end

      # Clear the destination cell on pattern mismatch.
      unless env = M1.match?(Term[], view.node.pattern, src.value)
        txns << dst.write(Term.rep)
        next
      end

      instance_rep = Alloy.render_rep(view.node.template, locals: env)

      # Remember that nothing changed in case nothing did.
      changed = true
      pass do
        next if digest.nil?
        assert dst.is_a?(Place::Occupied)
        next unless instance_rep == Term.rep(dst.value)

        changed = false
        view.node.nop.put(digest, true)
      end

      if changed
        txns << dst.write(instance_rep)
      end
    end

    hg.each(View::Many) do |view|
      next unless dst = hg.place?(view.addr, view.node.dst)

      row = Term::Dict.build do |commit|
        view.node.srcs.each do |src_edge|
          break unless src = hg.occupied_place?(view.addr, src_edge)

          commit << src.value
        end
      end

      # Not all source cells were found, abort. Remember to clear the destination cell.
      unless row.size == view.node.srcs.size
        txns << dst.write(Term.rep)
        next
      end

      if dst.is_a?(Place::Occupied)
        digest = Term.digest(Term.of(row), dst.value)
        next if view.node.nop.get?(digest) # unchanged
      end

      # Clear the destination cell on pattern mismatch.
      unless env = M1.match?(Term[], view.node.pattern, Term.of(row))
        txns << dst.write(Term.rep)
        next
      end

      instance_rep = Alloy.render_rep(view.node.template, locals: env)

      # Remember that nothing changed in case nothing did.
      changed = true
      pass do
        next if digest.nil?
        assert dst.is_a?(Place::Occupied)
        next unless instance_rep == Term.rep(dst.value)

        changed = false
        view.node.nop.put(digest, true)
      end

      txns << dst.write(instance_rep)
    end

    hg.each(View::OneOver) do |view|
      next unless src = hg.occupied_place?(view.addr, view.node.src)
      next unless dst = hg.place?(view.addr, view.node.dst)

      if dst.is_a?(Place::Occupied)
        digest = Term.digest(src.value, dst.value)
        next if view.node.nop.get?(digest) # unchanged
      end

      next unless env = M1.match?(Term[], view.node.pattern, src.value)

      instance_rep = Alloy.render_rep(view.node.template, locals: env)

      # Remember that nothing changed in case nothing did.
      changed = true
      pass do
        next if digest.nil?
        assert dst.is_a?(Place::Occupied)
        next unless instance_rep == Term.rep(dst.value)

        changed = false
        view.node.nop.put(digest, true)
      end

      txns << dst.write(instance_rep)
    end

    hg.each(View::ManyOver) do |view|
      row = Term::Dict.build do |commit|
        view.node.srcs.each do |src_edge|
          break unless src = hg.occupied_place?(view.addr, src_edge)

          commit << src.value
        end
      end

      next unless row.size == view.node.srcs.size
      next unless dst = hg.place?(view.addr, view.node.dst)

      if dst.is_a?(Place::Occupied)
        digest = Term.digest(Term.of(row), dst.value)
        next if view.node.nop.get?(digest) # unchanged
      end

      next unless env = M1.match?(Term[], view.node.pattern, Term.of(row))

      instance_rep = Alloy.render_rep(view.node.template, locals: env)

      # Remember that nothing changed in case nothing did.
      changed = true
      pass do
        next if digest.nil?
        assert dst.is_a?(Place::Occupied)
        next unless instance_rep == Term.rep(dst.value)

        changed = false
        view.node.nop.put(digest, true)
      end

      txns << dst.write(instance_rep)
    end

    hg.each(Delay) do |delay|
      if delay.node.countdown <= 1
        txns << replace(delay, delay.node.successor)
        next
      end

      txns << txn(delay, {1, delay.node.countdown - 1})
    end

    hg.each(Backsys::Single) do |backsys|
      next unless target = hg.occupied_place?(backsys.addr, backsys.node.edge)

      digest = Term.digest(target.value)

      next if backsys.node.nop.get?(digest)
      next unless rep = M1.backmapR?(backsys.node.backsys, target.value)

      if rep == Term.rep(target.value) # Unchanged, get out early to avoid hitting e.g. merge()
        backsys.node.nop.put(digest, true)
        next
      end

      txns << target.write(rep)
    end

    hg.each(Backsys::Template) do |backsys|
      next unless situated = EdgeTemplate.situate?(hg, backsys.addr, backsys.node.template)

      query = EdgeTemplate.render(backsys.node.template_dict, situated)

      digest = Term.digest(query)
      next if backsys.node.nop.get?(digest)

      next unless reply = M1.backmap?(backsys.node.backsys, Term.of(query))
      next unless reply = reply.as_d?

      if query == reply # unchanged
        backsys.node.nop.put(digest, true)
        next
      end

      txns << EdgeTemplate.writeback(hg, situated, reply)
    end

    hg.each(Parser::Transfer) do |parser|
      next unless src = hg.occupied_place?(parser.addr, parser.node.src)
      next unless text = src.value.as_s?
      next unless dst = hg.empty_place?(parser.addr, parser.node.dst)
      if error_edge = parser.node.error
        next unless error = hg.empty_place?(parser.addr, error_edge)
      end

      unless result = parser.node.cache.get?(text)
        task = Parser::Task.new(text, parser.node.grammar, parser.node.grammar_digest, parser.node.top)

        result = epoch.parser_access.result?(task)
        # Try computing inline (returns Result) or schedule (returns Nil).
        result ||= epoch.parser_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)

        if result
          parser.node.cache.put(text, result)
        end
      end

      case result
      in Nil
        # Result not available
      in Term
        txns << txn(src.write(Term.rep), dst.write(Term.rep(result)))
      in ParseKit::Err
        # Parse error has nowhere to go, so we clog the input.
        next if error.nil?

        repr = Term.of(:err, result.detail)
        txns << txn(src.write(Term.rep), error.write(Term.rep(repr)))
      end
    end

    hg.each(Parser::View) do |parser|
      next unless dst = hg.place?(parser.addr, parser.node.dst)

      src = hg.place?(parser.addr, parser.node.src)
      if error_edge = parser.node.error
        error = hg.place?(parser.addr, error_edge)
      end

      txn = [] of Txn

      pass do
        # If the source cell is absent or empty, clear target cell(s).
        unless src.is_a?(Place::Occupied) && (text = src.value.as_s?)
          txn << dst.write(Term.rep)
          txn << error.write(Term.rep) if error
          next
        end

        unless result = parser.node.cache.get?(text)
          task = Parser::Task.new(text, parser.node.grammar, parser.node.grammar_digest, parser.node.top)

          result = epoch.parser_access.result?(task)
          result ||= epoch.parser_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)

          if result
            parser.node.cache.put(text, result)
          end
        end

        case result
        in Nil
          # Result not available
          txn << dst.write(Term.rep)
          txn << error.write(Term.rep) if error
        in Term
          txn << dst.write(Term.rep(result))
          txn << error.write(Term.rep) if error
        in ParseKit::Err
          repr = Term.of(:err, result.detail)
          txn << dst.write(Term.rep)
          txn << error.write(Term.rep(repr)) if error
        end
      end

      txns << txn(txn)
    end

    hg.each(Rewriter::Transfer) do |rewriter|
      next unless src = hg.occupied_place?(rewriter.addr, rewriter.node.src)
      next unless dst = hg.empty_place?(rewriter.addr, rewriter.node.dst)

      task = Rewriter::Task.new(rewriter.node.rho, rewriter.node.cache, src.value)

      result = epoch.rewriter_access.result?(task)
      result ||= epoch.rewriter_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)
      next unless result # Result not available yet.

      txns << txn(src.write(Term.rep), dst.write(Term.rep(result)))
    end

    hg.each(Rewriter::View) do |rewriter|
      next unless dst = hg.place?(rewriter.addr, rewriter.node.dst)

      src = hg.place?(rewriter.addr, rewriter.node.src)
      unless src.is_a?(Place::Occupied)
        txns << dst.write(Term.rep)
        next
      end

      task = Rewriter::Task.new(rewriter.node.rho, rewriter.node.cache, src.value)

      result = epoch.rewriter_access.result?(task)
      result ||= epoch.rewriter_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)
      next unless result # Result not available yet.

      # If the current value at output is an extension of the output we've
      # just computed, e.g.,
      #
      #   current value at output:
      #     (+ 100 200 x: true y: true)
      #
      #   computed output:
      #     (+ 100 200)
      #
      # Then we leave the current value as-is. We did not update, and the current
      # value is more informative, so we leave it intact.
      #
      # This is basically like the `input == output` check below but more relaxed.
      next if dst.is_a?(Place::Occupied) && !Term.entry_changed?(dst.value, result)

      txns << dst.write(Term.rep(result))
    end

    hg.each(Rewriter::VersionedView) do |rewriter|
      next unless version = hg.place?(rewriter.addr, rewriter.node.version)

      unless dst = hg.place?(rewriter.addr, rewriter.node.dst)
        # Clear version (missing output cell).
        txns << version.write(Term.rep)
        next
      end

      # Find a single nonempty input cell.
      unless src = hg.occupied_place?(rewriter.addr, rewriter.node.src)
        # Clear output and version (missing input cell or input).
        txns << txn(version.write(Term.rep), dst.write(Term.rep))
        next
      end

      # Include rewriter node digest to ensure rule and spec changes trigger
      # recomputation of the result.
      digest = Term.digest(rewriter.node.original, src.value)
      next if version.value? == digest # Unchanged

      task = Rewriter::Task.new(rewriter.node.rho, rewriter.node.cache, src.value)

      result = epoch.rewriter_access.result?(task)
      result ||= epoch.rewriter_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)
      next unless result # Result not available yet.

      txns << txn(version.write(Term.rep_of(digest)), dst.write(Term.rep(result)))
    end

    hg.each(Rewriter::AsymmetricVersionedView) do |rewriter|
      next unless version = hg.place?(rewriter.addr, rewriter.node.version)

      unless dst = hg.place?(rewriter.addr, rewriter.node.dst)
        # Clear version (missing output cell).
        txns << version.write(Term.rep)
        next
      end

      # Find a single nonempty input cell.
      next unless src = hg.occupied_place?(rewriter.addr, rewriter.node.src)

      # Include rewriter node digest to ensure rule and spec changes trigger
      # recomputation of the result.
      digest = Term.digest(rewriter.node.original, src.value)

      if version.value? == digest
        # Input is the same as the one we've already seen, simply consume it.
        txns << src.write(Term.rep)
        next
      end

      task = Rewriter::Task.new(rewriter.node.rho, rewriter.node.cache, src.value)

      result = epoch.rewriter_access.result?(task)
      result ||= epoch.rewriter_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)
      next unless result # Result not available yet.

      txns << txn(
        src.write(Term.rep),
        version.write(Term.rep_of(digest)),
        dst.write(Term.rep(result)),
      )
    end

    hg.each(Rewriter::RegimeTarget) do |rewriter|
      next unless target = hg.occupied_place?(rewriter.addr, rewriter.node.target)

      target_digest = Term.digest(target.value)
      next if rewriter.node.nop.get?(target_digest) # unchanged

      task = Rewriter::Task.new(rewriter.node.rho, rewriter.node.cache, target.value)

      result = epoch.rewriter_access.result?(task)
      result ||= epoch.rewriter_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)
      next unless result # Result not available yet.

      if target == result # damaged or unchanged
        rewriter.node.nop.put(target_digest, true)
        next
      end

      txns << target.write(Term.rep(result))
    end

    hg.each(Rewriter::RegimeTemplate) do |rewriter|
      next unless situated = EdgeTemplate.situate?(hg, rewriter.addr, rewriter.node.template)

      query : Term::Dict
      query = EdgeTemplate.render(rewriter.node.template_dict, situated)
      query_digest = Term.digest(query)
      next if rewriter.node.nop.get?(query_digest) # unchanged

      task = Rewriter::Task.new(rewriter.node.rho, rewriter.node.cache, Term.of(query))

      reply = epoch.rewriter_access.result?(task)
      reply ||= epoch.rewriter_access.publish?(task, throttle: 64u64, deadline: 100.microseconds)
      next unless reply # Result not available yet.

      reply = reply.as_d?
      if reply.nil? || query == reply # damaged or unchanged
        rewriter.node.nop.put(query_digest, true)
        next
      end

      txns << EdgeTemplate.writeback(hg, situated, reply)
    end

    Fs.advance(epoch, hg, txns)

    hg.each(Timing::Sequencer) do |sequencer|
      # Maintain a set of active periods. Note that it *is* possible to get these from
      # the circuit instead of having to mutate this set. However, getting them from
      # the circuit is probably more expensive, but more importantly, it will also
      # bypass `guard`s. So if you have a sequencer inside an inactive guard, it'll
      # still be seen and it'll cause a wakeup. We clearly don't want that. By far,
      # the easiest way is to just maintain this set here of "live" (reachable) periods.
      epoch.time_periods << sequencer.node.period

      sequencerQ = sequencer.node.original

      # The (> _) term is called the *needle*. A sequencer can have zero or more
      # needles. A needle is moved forward, with wraparound, for each crossing.

      crossings = Timing.crossingcnt(epoch.time_checkpoint, epoch.time_now, sequencer.node.period)
      crossings.times do
        successor = sequencerQ.transaction do |commit|
          steps = sequencerQ.items.move(2)
          steps.each_with_index do |step, index|
            pred = steps[(index - 1) % steps.size]

            # If this step was active, then disable it.
            Term.matchpi?(step, %{(> term_)}) do
              step = term
            end

            # If this step had an active predecessor, then enable it.
            Term.matchpi?(pred, %{(> _)}) do
              step = Term.of(:>, step)
            end

            key = 2 + index
            commit.with(key, step)
          end
        end

        sequencerQ = Term.of(successor)
      end

      txns << replace(sequencer, sequencerQ)
    end

    hg.each(Timing::Ticker) do |ticker|
      epoch.time_periods << ticker.node.period

      crossings = Timing.crossingcnt(epoch.time_checkpoint, epoch.time_now, ticker.node.period)
      next if crossings.zero? # Fast path

      # (ticker _ ⏏)
      txns << txn(ticker, {2, ticker.node.state + ticker.node.step*Term[crossings]})
    end

    hg.each(Timing::Timesource) do |timesource|
      next unless target = hg.empty_place?(timesource.addr, timesource.node.target)

      epoch.time_periods << timesource.node.period

      crossings = Timing.crossingcnt(epoch.time_checkpoint, epoch.time_now, timesource.node.period)
      next if crossings.zero?

      txns << target.write(Term.rep(timesource.node.message))
    end

    hg.each(Timing::Lfo) do |lfo|
      epoch.time_periods << lfo.node.period

      crossings = Timing.crossingcnt(epoch.time_checkpoint, epoch.time_now, lfo.node.period)
      next if crossings.zero? # Fast path out

      next unless readout = Timing.sample(lfo.node.waveform, epoch.time_now)

      # (lfo _ ⏏)
      txns << txn(lfo, {2, readout})
    end

    hg.each(Timing::PendingTimer) do |timer|
      deadline = (epoch.time_now + timer.node.delay).total_nanoseconds.to_u64

      instant = String.build do |io|
        Timing::UNIVERSE.to_s(io, base: 62)
        io << ':'
        deadline.to_s(io, base: 62)
      end

      # (timer _ ⏏)
      txns << txn(timer, {2, {:wait, instant}})
    end

    hg.each(Timing::WaitingTimer) do |timer|
      # If universe does not match, we go back to the "resting" state.
      unless timer.node.universe == Timing::UNIVERSE
        # (timer _ ⏏)
        txns << txn(timer, {2, nil})
        next
      end

      if epoch.time_now < timer.node.deadline
        # Keep waiting
        epoch.time_deadlines << timer.node.deadline
        next
      end

      # We're past the deadline.
      # (timer _ ⏏)
      txns << txn(timer, {2, :ready})
    end

    hg.each(Timing::PendingCountdown) do |countdown|
      deadline = (epoch.time_now + countdown.node.delay).total_nanoseconds.to_u64

      instant = String.build do |io|
        Timing::UNIVERSE.to_s(io, base: 62)
        io << ':'
        deadline.to_s(io, base: 62)
      end

      # (countdown _ ⏏)
      txns << txn(countdown, {2, {:wait, 0, instant}})
    end

    hg.each(Timing::WaitingCountdown) do |timer|
      # If universe does not match, we restart the timer node.
      unless timer.node.universe == Timing::UNIVERSE
        # (countdown _ ⏏)
        txns << txn(timer, {2, :start})
        next
      end

      if epoch.time_now < timer.node.deadline
        # Keep waiting
        epoch.time_periods << timer.node.rate
        epoch.time_deadlines << timer.node.deadline

        crossings = Timing.crossingcnt(epoch.time_checkpoint, epoch.time_now, timer.node.rate)
        next if crossings.zero?

        progress = (epoch.time_now/timer.node.deadline).clamp(0.0..1.0)

        # (countdown _ (wait ⏏ _))
        txns << txn(timer, {2, 1, progress})
        next
      end

      # We're past the deadline.
      # (countdown _ ⏏)
      txns << txn(timer, {2, :ready})
    end

    hg.each(Timing::Clock) do |clock|
      epoch.time_periods << clock.node.rate

      crossings = Timing.crossingcnt(epoch.time_checkpoint, epoch.time_now, clock.node.rate)
      next if crossings.zero?

      readout = clock.node.format.format(Time.local(clock.node.location))

      # (clock _ ⏏)
      txns << txn(clock, {2, readout})
    end

    hg.each(Parity) do |parity|
      # The parity node doesn't activate until the left-hand side is occupied.
      # Only with an occupied left-hand side will it begin enforcing parity.
      next unless lplace = hg.occupied_place?(parity.addr, parity.node.lhs)
      lvalue = lplace.value

      rvalue = pass do
        case rhs = parity.node.rhs
        in Parity::EdgeRhs
          next unless rplace = hg.occupied_place?(parity.addr, rhs.edge)

          rplace.value
        in Parity::EdgeValueRhs
          next unless rplace = hg.occupied_place?(parity.addr, rhs.edge)
          next unless rdict = rplace.value.as_d?

          rdict[rhs.key]?
        end
      end

      next if lvalue == rvalue

      # Submit this as a separate transaction. This simply marks lplace as
      # parity-pending, which in turn declines all transactions that
      # concern it.
      txns << lplace.write(ParityPendingMutation.new)

      next unless situated = EdgeTemplate.situate?(hg, parity.addr, parity.node.template)

      query = EdgeTemplate.render(parity.node.template_dict, situated)
      next unless reply = M1.backmap?(parity.node.backsys, Term.of(query))
      next unless reply = reply.as_d?
      next if query == reply # unchanged

      txns << EdgeTemplate.writeback(hg, situated, reply)
    end

    hg.each(Resource) do |resource|
      entity = epoch.worldboard.single?(Worldboard::ResourceEntity, query: resource.node.query)
      if entity.nil?
        epoch.worldboard.spawn(Worldboard::ResourceEntity, resource.node.query)
        next
      end

      # (resource _ ⏏)  (resource _ ⏏_⏏)
      txns << txn(resource, {2, entity.response?})
    end

    hg.each(PathReading) do |path_reading|
      entity = epoch.worldboard.single?(Worldboard::PathReadingEntity, path: path_reading.node.path)
      if entity.nil?
        epoch.worldboard.spawn(Worldboard::PathReadingEntity, path_reading.node.path)
        next
      end

      # (path (_ reading) ⏏)  (path (_ reading) ⏏_⏏)
      txns << txn(path_reading, {2, entity.reading?})
    end

    hg.each(PathReport) do |path_report|
      entity = epoch.worldboard.single?(Worldboard::PathReportEntity, path: path_report.node.path)
      if entity.nil?
        epoch.worldboard.spawn(Worldboard::PathReportEntity, path_report.node.path)
        next
      end

      # (path (_ report) ⏏)  (path (_ report) ⏏_⏏)
      txns << txn(path_report, {2, entity.report?})
    end

    hg.each(CwdReport) do |path_report|
      cwd = Term::Dict.build do |commit|
        path = Ww.roots.cwd
        path.each_part do |part|
          commit << (part == "/" ? :/ : part)
        end
      end

      # (path (. report) ⏏)  (path (. report) ⏏_⏏)
      txns << txn(path_report, {2, cwd})
    end

    Database.advance(epoch, hg, txns)

    Net::SocketClient.advance(epoch, hg, txns)
    Net::HttpClient.advance(epoch, hg, txns)
  end

  # Performs one _t_ermspace _step_ on *world*. Returns the resulting world.
  #
  # During a termspace step, sensors exchange values with appearances.
  def tstep(ctx : Context, recognizer : Recognizer, world : Term) : Term
    root0 = ctx.last_tstep_root? || recognizer.recognize_world(Term.of)
    root1 = recognizer.recognize_world(world)
    ctx.last_tstep_root = root1

    if root1.is_a?(Inert)
      return world
    end

    summary = summarize(root1)
    unless summary.includes?(Sensor)
      return world
    end

    stimuli = [] of {NodeRef(Sensor), Array(Sensor::Stimulus)}
    notifications = [] of {NodeRef(Sensor), Array(Term)}

    # NOTE: Obviously this is a very naive solution, since it requires us to walk
    # through all sensors in the circuit. For transfer sensors this isn't a problem,
    # but for view sensors it is. Re-scanning all view sensors and rebuilding their
    # views all the time is rather bad.
    Sensor.each(root1) do |sensor, addr|
      next if sensor.is_a?(Sensor::Journal) # Journal sensors are handled below, separately.

      bucket = [] of Sensor::Stimulus
      Appearance.stimulate(root1, matching: sensor) do |stimulus|
        bucket << stimulus
      end

      if bucket.empty?
        # The following types of sensors can be skipped if they don't perceive
        # anything during this frame.
        next if sensor.is_a?(Sensor::Single)
      end

      # Sort the bucket by percept to achieve deterministic order.
      bucket.sort_by!(&.percept)

      stimuli << {NodeRef.new(addr, sensor), bucket}
    end

    if summary.includes?(Sensor::Journal)
      Sensor::Journal.each(root1) do |sensor, addr|
        events = [] of Term

        Appearance.diff(root0, root1, matching: sensor) do |event|
          case event
          in Appearance::Appeared
            events << Term.of(:appeared, event.percept)
          in Appearance::Disappeared
            events << Term.of(:disappeared, event.percept)
          end
        end

        # Sort events to achieve deterministic order.
        events.sort!

        notifications << {NodeRef.new(addr, sensor), events}
      end
    end

    if stimuli.empty? && notifications.empty?
      return world
    end

    hg = Hypergraph.new(root1)
    txns = [] of Txn

    stimuli.each do |sensor, bucket|
      case node = sensor.node
      when Sensor::Single
        next unless stimulus = bucket.single?

        # (sensor tspace_ ⏏)
        txns << txn(txn(sensor, {2, stimulus.percept}), stimulus.clear.call)
      when Sensor::SingleTemplate
        next unless stimulus = bucket.single?
        next unless target = hg.empty_place?(sensor.addr, node.tgt)

        instance_rep = Alloy.render_rep(node.template, locals: stimulus.features)
        txns << txn(target.write(instance_rep), stimulus.clear.call)
      when Sensor::View
        view = Term::Dict.build do |commit|
          commit.concat(bucket, &.percept)
        end

        txns << txn(sensor, {2, view})
      when Sensor::ViewTemplate
        next unless target = hg.place?(sensor.addr, node.tgt)

        view = Term::Dict.build do |commit|
          commit.concat(bucket) do |stimulus|
            Alloy.render_rep(node.template, locals: stimulus.features)
          end
        end

        txns << target.write(Term.rep_of(view))
      when Sensor::Batch
        next if bucket.empty?

        batch = Term::Dict.build do |commit|
          commit.concat(bucket, &.percept)
        end

        # (sensor (batch _*) ⏏)
        txns << txn(txn(sensor, {2, batch}), txn(bucket, &.clear.call))
      when Sensor::BatchTemplate
        next if bucket.empty?
        next unless target = hg.empty_place?(sensor.addr, node.tgt)

        batch = Term::Dict.build do |commit|
          commit.concat(bucket) do |stimulus|
            Alloy.render_rep(node.template, locals: stimulus.features)
          end
        end

        txns << txn(
          target.write(Term.rep_of(batch)),
          txn(bucket, &.clear.call),
        )
      when Sensor::Queue
        next if bucket.empty?

        # (sensor (queue _*) ⏏)
        # (sensor (queue _*) _ ⏏)
        # (sensor (queue _*) _ _ ⏏)
        # ...
        surface = sensor.node.original.transaction do |commit|
          commit.concat(bucket, &.percept)
        end

        txns << txn(replace(sensor, Term.of(surface)), txn(bucket, &.clear.call))
      when Sensor::QueueTemplate
        next if bucket.empty?
        next unless target = hg.occupied_place?(sensor.addr, node.tgt)
        next unless buffer = target.value.as_d?

        buffer = buffer.transaction do |commit|
          commit.concat(bucket) do |stimulus|
            Alloy.render_rep(node.template, locals: stimulus.features)
          end
        end

        txns << txn(
          target.write(Term.rep_of(buffer)),
          txn(bucket, &.clear.call),
        )
      end
    end

    notifications.each do |sensor, events|
      case node = sensor.node
      when Sensor::Journal
        next if events.empty?

        # (sensor (journal _*) ⏏)
        # (sensor (journal _*) _ ⏏)
        # (sensor (journal _*) _ _ ⏏)
        # ...
        surface = node.original.transaction do |commit|
          commit.concat(events)
        end

        txns << replace(sensor, Term.of(surface))
      end
    end

    if txns.empty?
      return world
    end

    # Merge transactions so that we have one final patch that we can apply
    # to the circuit.
    patch = merge(hg, txns)
    if patch.empty?
      return world
    end

    router = NodeAddrRouter.build(patch, &.itself)
    apply(root1, router)
  end

  def step(recognizer : Recognizer, world : Term, & : Hypergraph, Array(Txn) ->) : {Slice(Frame | Subframe), Term}
    root = recognizer.recognize_world(world)
    if root.is_a?(Inert)
      return Slice(Frame | Subframe).empty, world
    end

    history = Pf::Kit.stack_array(Frame | Subframe, 8)

    level = [] of ICircuit
    changes = Deque({ICircuit, Term}).new
    txns = [] of Txn

    MAX_STEP_DEPTH.times do |depth|
      assert level.empty?
      assert changes.empty?
      gather!(level, root, depth)
      break if level.empty?

      # TODO: in my sweetest dreams this is a parallel each. Currently though fn()
      # is not guaranteed to be thread-safe, nor is the choice of whether to go
      # parallel so easy. We'd need heuristics since it's not always cheap.
      while circuit = level.shift?
        hg = Hypergraph.new(seal(circuit))
        yield hg, txns
        next if txns.empty?

        # Merge transactions proposed by the block so that we have one final patch
        # that we can apply to the circuit.
        patch = merge(hg, txns)
        txns.clear

        next if patch.empty?

        router = NodeAddrRouter.build(patch, &.itself)
        changes << {circuit, apply(hg.root, router)}
      end

      next if changes.empty?

      # Deliver desired changes to target circuits. Target circuits will replace
      # themselves with their successors from *changes*.
      world = broadcast(changes, root, depth)

      subframe = Subframe.new(world)
      unless history.last? == subframe # Deduplicate consecutive subframes.
        history << subframe
      end

      assert changes.empty?, "broadcast() should have cleared changes"

      # If the patch changed something, we have to reparse to obtain the new tree.
      # This heavily relies on recognition cache for performance.
      root = recognizer.recognize_world(world)
      break if root.is_a?(Inert)
    end

    {history.to_unsafe_readonly_slice!, world}
  end

  # Slots beyond this depth are ignored by the instantiation process.
  # This limits infinite and deep recursion without forbidding practical
  # recursion and deep slot instantiation. This is basically Rack's notion
  # of a "call stack depth limit".
  SAFE_SLOT_DEPTH = 256u32

  # Represents a snapshot of a symbolic *world* at the *frame* granularity.
  defrecord Frame, world : Term

  # Represents a snapshot of a symbolic *world* at the *subframe* granularity.
  defrecord Subframe, world : Term

  def step(ctx : Context, recognizer : Recognizer, pool : RulePool, library : Term, world : Term, *, advance : Indexable(Advance) = {Rack.advance}) : {RulePool, Slice(Frame | Subframe)}
    library_root = recognizer.recognize_world(library)

    assembled = false

    # The only way a slot can create another slot is through deepening (i.e., it can
    # create or contain a child slot). Slot expansion terminates at `SAFE_SLOT_DEPTH`.
    # So we will need at most `SAFE_SLOT_DEPTH` expansion passes to reach the bottom,
    # assuming each successive level grows down.
    SAFE_SLOT_DEPTH.times do
      pred = world
      world_root = recognizer.recognize_world(world)
      pool, world = assemble(pool, library_root, world_root)
      break if pred == world

      assembled = true
    end

    history = Pf::Kit.stack_array(Frame | Subframe)
    if assembled
      history << Frame.new(world)
    end

    ctx.epoch do |epoch|
      _, world = step(recognizer, world) { |hg, txns| repair(hg, txns) }

      world1 = tstep(ctx, recognizer, world)
      unless world == world1
        _, world1 = step(recognizer, world1) { |hg, txns| repair(hg, txns) }
        history << Frame.new(world1)
        world = world1
      end

      subframes, world = step(recognizer, world) do |hg, txns|
        advance.each do |fn|
          fn.call(epoch, hg, txns)
        end
      end
      _, world = step(recognizer, world) { |hg, txns| repair(hg, txns) }

      history.concat(subframes)
      history << Frame.new(world)
    end

    {pool, history.to_unsafe_readonly_slice!}
  end

  class Rule
    include IGnd

    getter original : Term
    getter digest : UInt64 # TODO: Use something stronger than Term.hashcode!
    getter pattern : M1::Op::Any
    getter specificity : M1::Specificity
    getter template : Template

    # :nodoc:
    def initialize(@original, @digest, @pattern, @specificity, @template)
    end

    def self.signature : NodeSignature
      NodeSignature::SigRule
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end

    def_equals_and_hash @digest

    alias Template = AlloyTemplate | CallTemplate | ComponentTemplate

    defrecord CallTemplate, original : Term, alloy : Alloy::CompiledTemplate
    defrecord AlloyTemplate, alloy : Alloy::CompiledTemplate
    defrecord ComponentTemplate, bindings : Term::Dict, children : Slice(Node)
  end

  class ScopedRule
    getter rule : Rule
    getter scope : NodeAddr

    # :nodoc:
    def initialize(@rule, @scope)
    end

    def self.new(rule : Rule) : ScopedRule
      scope = NodeAddr.empty
      new(rule, scope, rule.digest)
    end

    # Returns the specificity of the underlying rule.
    def specificity : M1::Specificity
      @rule.specificity
    end

    # Returns `true` if this rule is visible (applicable) at the given *address*.
    def in_scope_at?(addr : NodeAddr) : Bool
      return false unless @scope.size <= addr.size

      # addr.starts_with?(@scope)
      @scope.each_with_index do |id, index|
        return false unless id == addr[index]
      end

      true
    end

    def_equals_and_hash @rule, @scope

    alias Invalidation = Update | Clear

    defrecord Update, rule : ScopedRule, rule_index : UInt32
    defrecord Clear, rule : ScopedRule

    def self.apply(circuit : ICircuit, pool : RulePool, invalidations : Indexable(Invalidation)) : Term
      summary = Rack.summarize(circuit)
      unless summary.includes?(Slot::Empty) || invalidations.present?
        return circuit.original
      end

      schedule = NodeAddrRouter::Builder(Term).new

      Rack.walk(circuit, Slot::Empty, depth_limit: SAFE_SLOT_DEPTH) do |slot, addr|
        # Rules are sorted ascending, iterate in reverse to get the most specific
        # rule first.
        (0u32...pool.rules.size.to_u32).reverse_each do |rule_index|
          scoped_rule = pool.rules[rule_index]
          next unless scoped_rule.in_scope_at?(addr)
          next unless env = M1.match?(Term[], scoped_rule.rule.pattern, slot.call)

          path = Pf::UPath32[rule_index]
          instance = RulePool.instantiate(pool, addr, path, scoped_rule.rule.template, env)
          # (slot _ ⏏)
          schedule[addr] = Term.morph(slot.original, {2, instance})
          break
        end

        true # descend
      end

      if invalidations.present?
        Rack.walk(circuit, Slot::Occupied, depth_limit: SAFE_SLOT_DEPTH) do |slot, addr|
          descend = true

          # Most specific go last.
          invalidations.reverse_each do |invalidation|
            scoped_rule = invalidation.rule
            next unless scoped_rule.in_scope_at?(addr)

            case invalidation
            in Update
              next unless env = M1.match?(Term[], scoped_rule.rule.pattern, slot.call)

              path = Pf::UPath32[invalidation.rule_index]
              instance = RulePool.instantiate(pool, addr, path, scoped_rule.rule.template, env)
              # (slot _ ⏏)
              schedule[addr] = Term.morph(slot.original, {2, instance})
            in Clear
              next unless M1.probe?(Term[], scoped_rule.rule.pattern, slot.call)

              # (slot _ ⏏)
              schedule[addr] = Term.morph(slot.original, {2, nil})
            end

            # Since we've replaced the contents of the slot there's no point in
            # descending. We only descend into slots that we didn't invalidate.
            descend = false
            break
          end

          descend
        end
      end

      Rack.apply(circuit, schedule.router)
    end

    def self.apply(circuit : Inert, pool : RulePool, invalidations : Indexable(Invalidation)) : Term
      assert invalidations.empty?
      circuit.original
    end
  end

  struct RulePool
    getter rules : Slice(ScopedRule)
    getter? library_digest : UInt64?
    getter? circuit_digest : UInt64?

    def initialize(@rules, @library_digest, @circuit_digest)
    end

    def self.new : RulePool
      new(Slice(ScopedRule).empty, nil, nil)
    end

    def self.collect(rules, hg : Hypergraph, scope : NodeAddr, addr : NodeAddr, node : Node) : Nil
      if node.is_a?(Rule)
        rules << ScopedRule.new(node, scope)
        return
      end

      case node
      in IInert, IGnd
      in Mixture
        collect(rules, hg, scope, addr, node.successor)
      in Scope
        # Switch to addr as scope.
        collect(rules, hg, addr, addr, node.successor)
      in IParent
        summary = Rack.summarize(node)
        return unless summary.includes?(Rule)

        node.fanout.each_node_with_key do |child, key|
          collect(rules, hg, scope, addr.append(key), child)
        end
      in Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(Rule)
        return unless node.passable?(hg, addr)

        collect(rules, hg, scope, addr, node.successor)
      end
    end

    # Populates *rules* with `ScopedRule`s in *world*.
    def self.collect(rules, world : ICircuit) : Nil
      hg = Hypergraph.new(world)
      scope = addr = NodeAddr.empty
      collect(rules, hg, scope, addr, world)
    end

    # :ditto:
    def self.collect(rules, world : Inert) : Nil
    end

    def self.invalidate(sink, old_pool : RulePool, new_pool : RulePool) : Nil
      old_rules = old_pool.rules.to_set
      new_rules = new_pool.rules.to_set

      updated = new_rules - old_rules
      retired = old_rules - new_rules

      unless updated.empty?
        # Since we have to know rule index, we have to iterate over new rules.
        new_rules.zip(0u32...new_rules.size.to_u32) do |rule, rule_index|
          next unless rule.in?(updated)

          sink << ScopedRule::Update.new(rule, rule_index)
        end
      end

      retired.each do |rule|
        sink << ScopedRule::Clear.new(rule)
      end
    end

    def self.instantiate(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, template : Rule::CallTemplate, env : Term::Dict) : Term
      call = Term.collapse(render_rep(pool, addr, path, template.alloy, env))
      instantiate_call?(pool, addr, path, call) || template.original
    end

    def self.instantiate(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, template : Rule::AlloyTemplate, env : Term::Dict) : Term
      Term.collapse(render_rep(pool, addr, path, template.alloy, env))
    end

    def self.instantiate(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, template : Rule::ComponentTemplate, env : Term::Dict) : Term
      interior = render_component_templates(pool, addr, path, template.children, env)

      instance = Term::Dict.build do |commit|
        # Components can be without a surface, such as:
        #
        #   (component
        #     (cell @a 0)
        #     (cell @b 0)
        #     (template
        #       (cell @c ^n)))
        #
        # This should be instantiated as (e.g., with n=123):
        #
        #   (module {}
        #     (cell @a 0)
        #     (cell @b 0)
        #     (cell @c 123))
        #
        # If the user tries to confuse a component by giving it multiple surfaces,
        # it, too, will have no surfaces, and will be instantiated like this.
        commit << :module

        bindings = Term::Dict.build do |commit|
          template.bindings.each_entry do |capture, inner|
            outer = env[capture]?
            commit.with(inner, outer)
          end
        end

        commit << bindings
        commit.concat(interior)
      end

      Term.of(instance)
    end

    def self.instantiate_call?(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, call : Term) : Term?
      # Rules are sorted ascending, iterate in reverse to get the most specific
      # rule first.
      (0u32...pool.rules.size.to_u32).reverse_each do |rule_index|
        # Prevent infinite recursion by keeping track of the path. Whenever we revisit
        # the same rule, we skip it. If no other rule matches, we emit `(slot ^call)` --
        # which delays further recursion until the *next* tick. Such pathological
        # recursion is forced to stop at the maximum recursion depth.
        next if rule_index.in?(path)

        scoped_rule = pool.rules[rule_index]
        next unless scoped_rule.in_scope_at?(addr)
        next unless env = M1.match?(Term[], scoped_rule.rule.pattern, call)

        return instantiate(pool, addr, path.append(rule_index), scoped_rule.rule.template, env)
      end
    end

    def self.render_rep(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, template : Alloy::CompiledTemplate, env : Term::Dict) : Term::Rep
      Alloy.render_rep(template, locals: env, primitive: render_primitive_eval(pool, addr, path))
    end

    def self.render_component_templates(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, children : Slice(Node), env : Term::Dict) : Slice(Term)
      children.to_readonly_slice do |child|
        render_component_templates(pool, addr, path, child, env)
      end
    end

    def self.render_component_templates(pool : RulePool, addr : NodeAddr, path : Pf::UPath32, node : Node, env : Term::Dict) : Term
      schedule = NodeAddrRouter::Builder(Term).new

      Rack.walk(node, TemplateLeaf) do |template, template_addr|
        # TemplateLeaf templates are always the form:
        #   (group ...)
        rep = render_rep(pool, addr, path, template.alloy, env)
        assert group = rep.single?

        Term.case(group) do
          # Collapse single-child groups.
          matchpi %{(group child_)} do
            # (group 100) -> 100
            schedule[template_addr] = child
          end

          otherwise do
            # (group)
            # (group 100 200 300)
            schedule[template_addr] = group
          end
        end

        false # no descend
      end

      Rack.apply(node, schedule.router)
    end

    def self.render_primitive_eval(pool : RulePool, addr : NodeAddr, path : Pf::UPath32) : Nitrene::Eval
      Nitrene::Eval.new do |it, vars, expr|
        Term.case(expr) do
          matchpi %{(embed call_)} do
            instantiate_call?(pool, addr, path, call) || expr
          end

          otherwise do
            Nitrene.inert
          end
        end
      end
    end
  end

  private def walk(hg : Hypergraph, addr : NodeAddr, node : Node, depth_limit : UInt32, fn : T, NodeAddr -> Bool) forall T
    return if depth_limit.zero?

    if node.is_a?(T)
      return unless fn.call(node, addr)
    end

    case node
    in IInert, IGnd
    in Mixture, Scope
      walk(hg, addr, node.successor, depth_limit, fn)
    in IParent
      node.fanout.each_node_with_key do |child, key|
        walk(hg, addr.append(key), child, depth_limit - 1, fn)
      end
    in Guard
      summary = Rack.summarize(node)
      return unless summary.includes?(T)
      return unless node.passable?(hg, addr)

      walk(hg, addr, node.successor, depth_limit, fn)
    end
  end

  private def walk(addr : NodeAddr, node : Node, depth_limit : UInt32, fn : T, NodeAddr -> Bool) forall T
    return if depth_limit.zero?

    if node.is_a?(T)
      return unless fn.call(node, addr)
    end

    case node
    in IInert, IGnd
    in Mixture, Scope
      walk(addr, node.successor, depth_limit, fn)
    in IParent
      node.fanout.each_node_with_key do |child, key|
        walk(addr.append(key), child, depth_limit - 1, fn)
      end
    in Guard
      walk(addr, node.successor, depth_limit, fn)
    end
  end

  def walk(circuit : ICircuit, cls : T.class, depth_limit : UInt32 = UInt32::MAX, &fn : T, NodeAddr -> Bool) forall T
    hg = Hypergraph.new(circuit)
    addr = NodeAddr.empty
    walk(hg, addr, circuit, depth_limit, fn)
  end

  def walk(circuit : Node, cls : T.class, depth_limit : UInt32 = UInt32::MAX, &fn : T, NodeAddr -> Bool) forall T
    addr = NodeAddr.empty
    walk(addr, circuit, depth_limit, fn)
  end

  def assemble(old_pool : RulePool, library : ICircuit | Inert, circuit : ICircuit | Inert) : {RulePool, Term}
    library_summary = summarize(library)
    circuit_summary = summarize(circuit)

    changed = true
    pass do
      next unless old_pool.library_digest? == library_summary.toplevel_rule_digest
      next unless old_pool.circuit_digest? == circuit_summary.toplevel_rule_digest

      # NOTE: Right now we're going the easy way and doing the full scan in case there
      # are scoped rules. This is OK because the typical case is this: library did not
      # change, circuit did not change, no scoped rules in both library and circuit. So
      # we can afford to wait a bit until rule scans caused by scoped rules become
      # a slowdown.
      next if library_summary.content.scoped_rule?
      next if circuit_summary.content.scoped_rule?

      changed = false
    end

    new_pool = old_pool
    invalidations = Pf::Kit.stack_array(ScopedRule::Invalidation)

    pass do
      next unless changed

      rules = Pf::Kit.stack_array(ScopedRule)
      RulePool.collect(rules, library)
      RulePool.collect(rules, circuit)
      # Sort rules *ascending* by specificity.
      rules.sort_by!(&.specificity)

      new_pool = RulePool.new(
        rules.to_unsafe_readonly_slice!,
        library_summary.toplevel_rule_digest,
        circuit_summary.toplevel_rule_digest,
      )

      RulePool.invalidate(invalidations, old_pool, new_pool)

      # Sort invalidations *ascending* by specificity.
      invalidations.sort_by!(&.rule.specificity)
    end

    world = ScopedRule.apply(circuit, new_pool, invalidations)
    {new_pool, world}
  end

  # Performs *frame fusion*.
  #
  # *Frame fusion* is a fancy way of saying "If the next frame has all
  # changes of the current one, then we don't need to show the current one
  # to the user; they'll see the changes in the next frame anyway". In other
  # words, if the next frame *subsumes* the current one, the current one is skipped.
  #
  # Calls *fn* with frames to show to the user.
  #
  # This method may yield duplicate consecutive frames, and it is the caller's
  # responsibility to filter them out.
  #
  # *pred* is the last frame seen by the user. Usually this would be the last
  # frame produced by this method. Otherwise it would be the very first circuit,
  # which the caller itself should show to the user as the first frame.
  def fuse(recognizer : Recognizer, pred : Term, objects : Indexable(T), & : T -> Term?) : Slice(Term) forall T
    frames = Pf::Kit.stack_array(Term)

    objects.each do |object|
      next unless frame = yield object
      frames << frame
    end

    if frames.empty?
      return Slice[pred]
    end

    if frame = frames.single?
      return Slice[frame]
    end

    assert frames.size >= 2

    fusedseq = Pf::Kit.stack_array(Term)

    index = 0
    frame = frames[index]

    behind = fuse_map(recognizer, pred)
    current = fuse_map(recognizer, frame)

    loop do
      unless succ = frames[index + 1]?
        fusedseq << frame unless fusedseq.last? == frame # dedupe
        break
      end

      ahead = fuse_map(recognizer, succ)
      behind_vs_current = fuse_changeset(behind, current)
      behind_vs_ahead = fuse_changeset(behind, ahead)

      begin
        # Skip current frame if all its changes are also present in the next frame.
        next if behind_vs_current.subset_of?(behind_vs_ahead)

        fusedseq << frame unless fusedseq.last? == frame # dedupe
      ensure
        frame = succ
        index += 1

        behind = current
        current = ahead
      end
    end

    fusedseq.to_unsafe_readonly_slice!
  end

  # :nodoc:
  alias FuseChange = FuseUpdated | FuseRemoved

  # :nodoc:
  defrecord FuseUpdated, addr : NodeAddr, node : Term
  # :nodoc:
  defrecord FuseRemoved, addr : NodeAddr

  # TODO: If we use ParseTrees instead of Hash(NodeAddr, Term)s, we'll be able
  # to skip a lot of work!
  private def fuse_changeset(pred : Hash(NodeAddr, Term), succ : Hash(NodeAddr, Term)) : Set(FuseChange)
    changes = Set(FuseChange).new

    pred.each do |addr, node|
      next if succ.has_key?(addr)

      changes << FuseRemoved.new(addr)
    end

    succ.each do |addr, node|
      next if pred[addr]? == node

      changes << FuseUpdated.new(addr, node)
    end

    changes
  end

  private def fuse_map(recognizer : Recognizer, world : Term)
    nodes = {} of NodeAddr => Term
    circuit = recognizer.recognize_world(world)
    fuse_map(nodes, NodeAddr.empty, circuit)
    nodes
  end

  private def fuse_map(nodes : Hash, addr : NodeAddr, node : Node) : Nil
    case node
    in IInert, IGnd
      nodes[addr] = node.original
    in Mixture, Scope
      fuse_map(nodes, addr, node.successor)
    in IParent
      node.fanout.each_node_with_key do |child, key|
        fuse_map(nodes, addr.append(key), child)
      end
    in Guard
      fuse_map(nodes, addr, node.successor)
    end
  end

  # A high-level API for Rack.
  class Simulator
    alias Effect = Display | Wait | Halt

    defrecord Display, frame : Term
    defrecord Wait, deadline : Time::Instant?, smart: true
    defrecord Halt

    enum Grain
      Frames
      Subframes
    end

    @displayed : Term

    def initialize(@signal : BlockingSignal, @grain : Grain, @measure : Bool = false)
      # Generate a token they won't be able to guess. Yeah, the whole approach is
      # pretty gnarly, I agree.
      token = Term[Random::Secure.rand(UInt64)]

      @ctx = Context.new(@signal)
      @pool = RulePool.new
      @recognizer = DefaultRecognizer.new(token)
      @pending = Deque(Effect).new
      @displayed = Term.of
      @t = [] of Time::Span
      @epoch = 0u64
    end

    def self.new(grain : Grain = :frames) : Simulator
      signal = BlockingSignal.new
      new(signal, grain)
    end

    private def measure(&)
      unless @measure
        return yield
      end

      t0 = Time.instant
      result = yield
      t1 = Time.instant
      dt = t1 - t0

      @t << dt
      @t.shift if @t.size > 32

      result
    end

    # Returns median frametime.
    def median : Time::Span
      if @t.empty?
        return Time::Span::ZERO
      end

      @t.median
    end

    # Blocks the calling fiber until *effect* resolves.
    def suspend(effect : Wait) : Nil
      if deadline = effect.deadline?
        @epoch = @signal.wait_until(@epoch, deadline - Time.instant)
      else
        @epoch = @signal.wait(@epoch)
      end
    end

    # The most low-level way to use a simulator.
    #
    # Usage could look like this:
    #
    # ```
    # seed = ML.document(<<-WWML)
    # (cell @x 0)
    # (cell @y)
    # (feed @x @y @x)
    # WWML
    #
    # simulator = Rack::Simulator.new
    # world = seed
    # loop do
    #   world, effect = simulator.next(world)
    #
    #   case effect
    #   in Rack::Simulator::Display
    #     puts ML.display(effect.frame)
    #   in Rack::Simulator::Wait
    #     simulator.suspend(effect)
    #   in Rack::Simulator::Halt
    #     break
    #   end
    # end
    # ```
    def next(library : Term, world : Term) : {Term, Effect}
      # Exhaust pending effects.
      if effect = @pending.shift?
        return world, effect
      end

      @pool, frameseq = measure { Rack.step(@ctx, @recognizer, @pool, library, world) }

      # When all frames are the same, this means the symbolic world didn't make
      # any progress on its own. Note that we check all frames to avoid ABA. Although
      # I don't know whether ABA matters here...
      unless frameseq.all? { |frame| frame.world == world }
        case @grain
        in .frames?
          fusedseq = Rack.fuse(@recognizer, @displayed, frameseq) do |frame|
            frame.is_a?(Frame) ? frame.world : nil
          end
        in .subframes?
          fusedseq = Rack.fuse(@recognizer, @displayed, frameseq, &.world)
        end

        fusedseq.each do |frame|
          @pending << Display.new(frame)
          @displayed = frame
          world = frame
        end
      end

      @recognizer.sweep

      if effect = @pending.shift?
        return world, effect
      end

      if deadline = @ctx.deadline?
        return world, Wait.new(deadline)
      end

      if @ctx.pending?
        # No deadlined wait so let's do an indefinite wait.
        return world, Wait.new(deadline: nil)
      end

      # Nothing to wait for and circuit didn't make any progress, halt.
      {world, Halt.new}
    end

    # A shorthand for `next` with an empty library.
    def next(world : Term) : {Term, Effect}
      library = Term.of
      self.next(library, world)
    end

    # Eliminates the `Wait` branch of `next`.
    #
    # Usage could look like this:
    #
    # ```
    # seed = ML.document(<<-WWML)
    # (cell @x 0)
    # (cell @y)
    # (feed @x @y @x)
    # WWML
    #
    # simulator = Rack::Simulator.new
    # world = seed
    # loop do
    #   world, effect = simulator.blocking_next(world)
    #
    #   case effect
    #   in Rack::Simulator::Display
    #     puts ML.display(effect.frame)
    #   in Rack::Simulator::Halt
    #     break
    #   end
    # end
    # ```
    def blocking_next(*args, **kwargs) : {Term, Display | Halt}
      loop do
        world, effect = self.next(*args, **kwargs)

        case effect
        in Display, Halt
          return world, effect
        in Wait
          suspend(effect)
        end
      end
    end

    # Blocks until all subordinate background tasks / workers and so on terminate.
    # Part of a well-formed Simulator teardown routine.
    def shutdown : Nil
      @ctx.shutdown
    end
  end

  # Maps node ids to objects of type *T*.
  struct NodeTable(T)
    include Enumerable({NodeAddr, T})

    getter size : Int32

    # :nodoc:
    def initialize(@size, @keysptr : NodeAddr*, @valuesptr : T*)
    end

    # :nodoc:
    def self.new(keys : Slice(NodeAddr), values : Slice(T)) : NodeTable
      assert keys.size == values.size

      new(keys.size, keys.to_unsafe, values.to_unsafe)
    end

    # Builds a `NodeTable` from a mutable *hash* in one go, avoiding intermediate
    # allocations. Transforms values of *hash* using the block.
    def self.new(hash : Hash(NodeAddr, V), & : V -> T) : NodeTable(T) forall V, T
      keys = Pointer(T).malloc(hash.size)
      values = Pointer(T).malloc(hash.size)

      cursor = 0u32
      hash.each do |addr, value|
        keys[cursor] = addr
        values[cursor] = yield value
        cursor += 1
      end

      new(keys, values)
    end

    # Constructs an empty node table.
    def self.new : NodeTable
      new(size: 0, keysptr: Pointer(NodeAddr).null, valuesptr: Pointer(T).null)
    end

    protected def keys : Slice(NodeAddr)
      @keysptr.to_slice(@size)
    end

    protected def values : Slice(T)
      @valuesptr.to_slice(@size)
    end

    # Returns `true` if this node table includes an entry for *id*.
    def includes?(addr : NodeAddr) : Bool
      keys.includes?(addr)
    end

    # Returns the value associated with *addr*.
    def []?(addr : NodeAddr) : T?
      return unless rank = keys.index(addr)

      @valuesptr[rank]
    end

    # NOTE: Order of *T*s shouldn't matter for the block.
    def merge(other : NodeTable(T), & : T, T -> T) : NodeTable(T)
      sm, lg = size < other.size ? {self, other} : {other, self}

      memo = lg

      sm.each do |id, value1|
        value = value1
        if value0 = lg[id]?
          value = yield value0, value1
        end

        memo = memo.assoc(id, value)
      end

      memo
    end

    # Yields each entry in this table.
    def each(& : {NodeAddr, T} ->) : Nil
      keys.each_with_index do |addr, index|
        yield({addr, @valuesptr[index]})
      end
    end

    # Extends or updates this table with a new *value* for *id*. Returns
    # the resulting table.
    def assoc(addr : NodeAddr, value : T) : NodeTable
      index = keys.index(addr) || keys.size

      if addr.in?(keys) # update at index
        return NodeTable.new(keys, Slice.join({values.trim(index)}, {value}, {values + index + 1}))
      end

      # insert at index
      NodeTable.new(
        Slice.join({keys.trim(index)}, {addr}, {keys + index}),
        Slice.join({values.trim(index)}, {value}, {values + index}),
      )
    end

    # Removes the value for *id* from this table, if any. Returns the resulting table.
    def dissoc(addr : NodeAddr) : NodeTable
      unless index = keys.index(addr)
        return self
      end

      NodeTable.new(
        Slice.join({keys.trim(index)}, Tuple.new, {keys + index + 1}),
        Slice.join({values.trim(index)}, Tuple.new, {values + index + 1}),
      )
    end

    def pretty_print(pp)
      pp.list("NodeTable[", self, "]") do |addr, rep|
        pp.group do
          addr.pretty_print(pp)
          pp.text " =>"
          pp.nest do
            pp.breakable
            rep.pretty_print(pp)
          end
        end
      end
    end

    def_equals_and_hash @keys, values
  end

  alias Mutation = NodeMutation | CellMutation | PreparedCellMutation | PartMutation | ParityPendingMutation

  # Asks a node to replace itself completely with *successor*.
  defrecord NodeMutation, successor : Term

  # Asks a cell node to set its value to *rep*.
  defrecord CellMutation, rep : Term::Rep

  # Asks a cell node to set its value to *rep*. Provides the cell's *original* term to
  # avoid a node address lookup.
  defrecord PreparedCellMutation, rep : Term::Rep, original : Term

  # Asks a cell node to set its part to *rep*. *path* is a path through `rack.part`
  # nodes leading to *rep*.
  # defrecord PartMutation, path : Slice(NodeAddr), rep : Term::Rep
  defrecord PartMutation, rep : Term::Rep

  defrecord ParityPendingMutation

  # A special token that "poisons" transactions and leads to their unconditional
  # rejection at the appropriate top-level point.
  defrecord TxnCancel

  alias Txn = MutationTable | TxnCancel

  struct MutationTable
    def initialize
      @table = NodeTable(Slice(Mutation)).new
    end

    # :nodoc:
    def initialize(@table)
    end

    # Constructs a node table with an entry mapping *addr* to *value*.
    def self.assoc(addr : NodeAddr, mutation : Mutation) : MutationTable
      table = NodeTable(Slice(Mutation)).new
      new(table.assoc(addr, Slice[mutation.as(Mutation)]))
    end

    def simple? : Bool
      @table.all? { |_, mutations| mutations.single?.as?(PreparedCellMutation) }
    end

    def each_mutation(& : NodeAddr, Mutation ->) : Nil
      @table.each do |addr, mutations|
        mutations.each do |mutation|
          yield addr, mutation
        end
      end
    end

    def |(other : MutationTable) : MutationTable
      table = @table.merge(other.@table) { |mutations0, mutations1| mutations0 + mutations1 }
      MutationTable.new(table)
    end
  end

  # Constructs a `NodeMutation` transaction.
  def replace(ref : NodeRef, node : Term) : Txn
    MutationTable.assoc(ref.addr, NodeMutation.new(node))
  end

  # Constructs an empty transaction.
  def txn : Txn
    MutationTable.new.as(Txn)
  end

  # Constructs a transaction using `Term.morph` with *morphseq* over the original term
  # of the *ref*erred node.
  def txn(ref : NodeRef, *morphseq) : Txn
    replace(ref, Term.morph(ref.node.original, *morphseq))
  end

  def txn(objects : Enumerable(T), & : T, Int32 -> Txn?) : Txn forall T
    memo = txn

    objects.each_with_index do |object, index|
      result = yield object, index

      case {memo, result}
      in {_, Nil}, {Nil, _}
      in {_, TxnCancel}, {TxnCancel, _}
        memo = TxnCancel.new # TxnCancel "poisons" transactions.
      in {MutationTable, MutationTable}
        memo |= result
      end
    end

    memo
  end

  # Combines multiple *morphseq* transactions.
  def txn(objects : Enumerable(Node), *morphseq) : Txn
    txn(objects) { |object| txn(object, *morphseq) }
  end

  # Combines multiple transactions.
  def txn(txns : Enumerable(Txn)) : Txn
    txn(txns, &.itself)
  end

  # :ditto:
  def txn(*txns : Txn) : Txn
    txn(txns)
  end

  alias CommitTable = Hash(NodeAddr, Array(Commit))

  # A mutation that belongs to a transaction. *txn id*s are issued by `flatten`;
  # they are not globally unique.
  defrecord Commit, txn_id : UInt32, mutation : Mutation

  # Converts a list of transactions (mostly mutation tables) to one table where node
  # ids are mapped to mutations made to that node. Each mutation is annotated with its
  # transaction's id, derived from transaction index in *txns*, to be able to reject
  # transactions later. The result (transaction id plus mutation) is called a `Commit`,
  # hence `CommitTable`.
  def flatten(txns : Indexable(Txn)) : CommitTable
    commits = {} of NodeAddr => Array(Commit)

    txns.zip(0u32...txns.size.to_u32) do |txn, txn_id|
      next if txn.is_a?(TxnCancel)

      txn.each_mutation do |addr, mutation|
        bucket = commits.put_if_absent(addr) { [] of Commit }
        bucket << Commit.new(txn_id, mutation)
      end
    end

    commits
  end

  alias MergeTable = Hash(NodeAddr, Array(MergeCommit))

  defrecord MergeCommit, txn_ids : Pf::USet32, term : Term

  alias ReplacementTable = Array({NodeAddr, Term})

  # Turns a merge table into a replacement table.
  #
  # A merge table contains competing replacements for each node, along with
  # transaction metadata.
  #
  # A replacement table is produced by selecting just one replacement among
  # competing ones -- or by merging competing ones, depending on the preferred
  # *merge policy*. Alternatively, replacements (and their corresponding transactions)
  # can be rejected. The result is simply a map of node ids to replacement terms.
  #
  # Uses the block to query for the *original* node term and its desired merge policy.
  def resolve(mergetab : MergeTable, txns_declined : Pf::USet32, & : NodeAddr -> {Term, MergePolicy}) : ReplacementTable
    normalized = {} of NodeAddr => {Term, MergePolicy, Array(MergeCommit)}
    mergetab.each do |addr, commits|
      original, merge_policy = yield addr

      contributions = [] of MergeCommit

      # Get rid of commits that do not actually change the node. In theory,
      # commits can appear here, though in practice we try to filter them
      # out much earlier. We refer to the other commits -- the ones that
      # do change the node -- contributions.
      commits.each do |commit|
        next if commit.term == original

        # MergeSeq commits are not bucketized. The semantics of MergeSeq is such
        # that only one transaction should ever win. Bucketizing would allow multiple
        # transactions to win if they all agree on the replacement term.
        if merge_policy.is_a?(MergeSeq)
          contributions << commit
          next
        end

        bucket_index = contributions.index { |contrib| contrib.term == commit.term }
        if bucket_index.nil?
          contributions << commit
          next
        end

        bucket0 = contributions[bucket_index]
        bucket1 = MergeCommit.new(bucket0.txn_ids + commit.txn_ids, bucket0.term)
        contributions[bucket_index] = bucket1
      end

      next if contributions.empty?

      normalized[addr] = {original, merge_policy, contributions}
    end

    verdicts = normalized.transform_values do |(original, policy, commits)|
      verdict(original, policy, commits)
    end

    # Calculate global rejection set.
    normalized.each do |addr, (_, _, commits)|
      case verdict = verdicts[addr]
      in MergeCommit
        commits.each do |commit|
          next if commit == verdict
          txns_declined += commit.txn_ids
        end
      in CompositeMergeCommit
        commits.each do |commit|
          next if verdict.components.any? { |(candidate, _)| candidate == commit }
          txns_declined += commit.txn_ids
        end
      end
    end

    replacements = [] of {NodeAddr, Term}

    verdicts.each do |addr, verdict|
      case verdict
      in MergeCommit
        next if (verdict.txn_ids - txns_declined).empty?

        replacements << {addr, verdict.term}
      in CompositeMergeCommit
        program = Term::Diff::Mutation.new
        survived = false

        verdict.components.each do |commit, actions|
          next if (commit.txn_ids - txns_declined).empty?
          next if actions.empty?

          actions.each do |action|
            program << action
          end
          survived = true
        end

        next unless survived

        original, _, _ = normalized[addr]
        replacements << {addr, Term.of(program.apply(original.as_d))}
      end
    end

    replacements
  end

  defrecord CompositeMergeCommit, components : Array({MergeCommit, Array(Term::Diff::Action)})

  private def verdict(original : Term, policy : MergeSeq, commits : Array(MergeCommit)) : MergeCommit
    assert commits.present?

    commits.min_by(&.term)
  end

  private def verdict(original : Term, policy : MergeDiff, commits : Array(MergeCommit)) : MergeCommit | CompositeMergeCommit
    assert commits.present?

    # No conflict is possible, so no diff.
    if commit = commits.single?
      return commit
    end

    diffed = commits.compact_map do |commit|
      next unless actions = Term.diff?(original, commit.term, depth_limit: policy.depth_limit)
      {commit, actions}
    end

    conflicted = Pf::USet32[]
    (0u32...diffed.size.to_u32).each do |i|
      a_commit, a_actions = diffed[i]

      (i + 1...diffed.size.to_u32).each do |j|
        b_commit, b_actions = diffed[j]
        next if Term::Diff.compatible?(a_actions, b_actions)

        # Both sides of any conflict are rejected.
        conflicted = conflicted.add(i).add(j)
      end
    end

    survivors = [] of {MergeCommit, Array(Term::Diff::Action)}

    (0u32...diffed.size.to_u32).each do |i|
      commit, actions = diffed[i]
      next if conflicted.includes?(i)

      survivors << {commit, actions}
    end

    # Sort for deterministic order?
    survivors.sort_by! { |commit, _| commit.term }

    CompositeMergeCommit.new(survivors)
  end

  defrecord CoalescedCellMutation, txn_ids : Pf::USet32, rep : Term::Rep

  def coalesce(reference : Term, commits : Array(Commit)) : {Array(CoalescedCellMutation), Pf::USet32}
    offspring = [] of CoalescedCellMutation
    declined = Pf::USet32[]

    programs = Pf::Kit.stack_array(Array(Term::Diff::Action), 4)
    program_txn_ids = Pf::Kit.stack_array(UInt32, 4)

    commits.each do |commit|
      next unless mutation = commit.mutation.as?(PartMutation)

      if mutation.rep.empty?
        # For example:
        #
        #   (cell @x 100)
        #   (part (@x @y) y_)
        #   (discard @y)
        offspring << CoalescedCellMutation.new(Pf::USet32[commit.txn_id], mutation.rep)
        next
      end

      successor = Term.collapse(mutation.rep)
      unless program = Term.diff?(reference, successor)
        # For example:
        #
        #   (cell @x 100)
        #   (part (@x @y) y_)
        #   (feed @z @y)
        #   (cell @z 200) ;; 200 != 100, so diff?() returns `nil`
        offspring << CoalescedCellMutation.new(Pf::USet32[commit.txn_id], mutation.rep)
        next
      end

      # For example:
      #
      #   (cell @x {a: 100, b: 200})
      #   (part (@x @a) {¦ a_}) ;; changing @a produces programs[0]
      #   (part (@x @b) {¦ b_}) ;; changing @b produces programs[1]
      programs << program
      program_txn_ids << commit.txn_id
    end

    if programs.empty?
      return offspring, declined
    end

    # Find conflicting programs.
    conflicts = Pf::USet32[]

    (0u32...programs.size.to_u32).each_with_index do |i|
      next if i.in?(conflicts)

      p = programs[i]

      (i + 1...programs.size.to_u32).each do |j|
        next if j.in?(conflicts)

        q = programs[j]
        next if Term::Diff.compatible?(p, q)

        conflicts = conflicts.add(i).add(j)
      end
    end

    # Carry out mutation.
    pass do
      accepted = Pf::USet32[]
      mutation = Term::Diff::Mutation.new

      programs.zip(program_txn_ids, 0u32...programs.size.to_u32) do |program, txn_id, i|
        # Decline transactions associated with conflicting programs.
        if i.in?(conflicts)
          declined = declined.add(txn_id)
          next
        end

        program.each { |action| mutation << action }
        accepted = accepted.add(txn_id)
      end

      dict0 = reference.as_d
      dict1 = mutation.apply(dict0)
      offspring << CoalescedCellMutation.new(accepted, Term.rep_of(dict1))
    end

    {offspring, declined}
  end

  # Coalesces nodes that behave like empty cells. They look like [_ _], where [_ _ ⏏] is
  # intended for a value stored in the node.
  #
  # Empty cells and other empty cell-like nodes understand `CellMutation`s.
  def coalesce_empty_cell_like(node, commits : Array(Commit)) : {Array(MergeCommit), Pf::USet32}
    merge_commits = [] of MergeCommit
    declined = Pf::USet32[]

    commits.each do |commit|
      case mutation = commit.mutation
      in NodeMutation, PartMutation, ParityPendingMutation
        declined = declined.add(commit.txn_id)
      in CellMutation, PreparedCellMutation
        value = mutation.rep.empty? ? nil : Term.collapse(mutation.rep)
        merge_commits << MergeCommit.new(Pf::USet32[commit.txn_id], Term.morph(node.original, {2, value}))
      end
    end

    {merge_commits, declined}
  end

  # Coalesces nodes that behave like occupied cells. They look like [_ _ value_].
  #
  # Occupied cells and other occupied cell-like nodes understand `CellMutation`s and
  # `PartMutation`s. The latter are coalesced into a single `CellMutation`. Later, it
  # can potentially compete with other `CellMutation`s (according to the cell's
  # merge policy).
  def coalesce_occupied_cell_like(node, commits : Array(Commit)) : {Array(MergeCommit), Pf::USet32}
    merge_commits = [] of MergeCommit
    coalesced, declined = coalesce(node.value, commits)

    commits.each do |commit|
      case mutation = commit.mutation
      in NodeMutation, PartMutation, ParityPendingMutation
      in CellMutation, PreparedCellMutation
        value = mutation.rep.empty? ? nil : Term.collapse(mutation.rep)
        merge_commits << MergeCommit.new(Pf::USet32[commit.txn_id], Term.morph(node.original, {2, value}))
      end
    end

    coalesced.each do |commit|
      value = commit.rep.empty? ? nil : Term.collapse(commit.rep)
      merge_commits << MergeCommit.new(commit.txn_ids, Term.morph(node.original, {2, value}))
    end

    {merge_commits, declined}
  end

  # Generic nodes understand `NodeMutation`.
  def coalesce_generic(node, commits : Array(Commit)) : {Array(MergeCommit), Pf::USet32}
    merge_commits = [] of MergeCommit
    declined = Pf::USet32[]

    commits.each do |commit|
      case mutation = commit.mutation
      in CellMutation, PreparedCellMutation, PartMutation, ParityPendingMutation
        declined = declined.add(commit.txn_id)
      in NodeMutation
        merge_commits << MergeCommit.new(Pf::USet32[commit.txn_id], mutation.successor)
      end
    end

    {merge_commits, declined}
  end

  def coalesce(node : Node, commits : Array(Commit)) : {Array(MergeCommit), Pf::USet32}
    # If this node contains the ParityPendingMutation -- a "token" mutation
    # that anyone can propose to reject all transactions concerning the node --
    # we decline everything.
    if commits.any?(&.mutation.is_a?(ParityPendingMutation))
      declined = Pf::USet32.transaction do |txn_ids|
        commits.each do |commit|
          txn_ids << commit.txn_id
        end
      end
      return [] of MergeCommit, declined
    end

    case node
    when Cell::Empty, Outlet::Empty, Field::Empty
      coalesce_empty_cell_like(node, commits)
    when Cell::Occupied, Outlet::Occupied, Field::Occupied
      coalesce_occupied_cell_like(node, commits)
    else
      coalesce_generic(node, commits)
    end
  end

  def merge(hg : Hypergraph, txns : Indexable(Txn)) : ReplacementTable
    # Immediately, try handling the typical case as quickly as possible. Our general
    # algorithm is fairly slow.
    pass do
      next unless txn = txns.single?
      next unless txn.is_a?(MutationTable)
      next unless txn.simple?
      # A *simple* transaction consists of:
      #   addr => [PreparedCellMutation]

      replacements = ReplacementTable.new

      txn.each_mutation do |addr, mutation|
        assert mutation.is_a?(PreparedCellMutation)
        value = mutation.rep.empty? ? nil : Term.collapse(mutation.rep)
        replacements << {addr, Term.morph(mutation.original, {2, value})}
      end

      return replacements
    end

    commits = flatten(txns)

    # Prefetch ground nodes onto the stack (most of the times).
    gnds = Pf::Kit.stack_array({NodeAddr, IGnd})
    commits.each_key do |addr|
      gnd = Hypergraph.descend_gnd(hg.root, addr)
      gnds << {addr, gnd}
    end

    txns_declined = Pf::USet32[]

    mergetab = commits.transform_values do |bucket, addr|
      _, gnd = gnds.find! { |key, _| key == addr }
      merge_commits, declined = coalesce(gnd, bucket)
      txns_declined += declined
      merge_commits
    end

    resolve(mergetab, txns_declined) do |addr|
      _, gnd = gnds.find! { |key, _| key == addr }
      {gnd.original, gnd.merge_policy}
    end
  end
end

# transcribe

module ::Ww::Rack
  def transcribe(report : PathService::DirListing) : Term
    result = Term::Dict.build do |commit|
      commit << :dir
      commit.with(:timestamp, report.timestamp.to_s)
      commit.concat(report.entries) { |entry| transcribe(entry) }
    end

    Term.of(result)
  end

  def transcribe(report : PathService::FileListing) : Term
    Term.of(:file,
      timestamp: report.timestamp.to_s,
      size: transcribe(Bytesize.new(report.bytesize)),
    )
  end

  def transcribe(report : PathService::Absent) : Term
    Term.of(:absent, report.detail)
  end

  def transcribe(report : PathService::DirEntry) : Term
    Term.of(:dir, report.path.basename)
  end

  def transcribe(report : PathService::FileEntry) : Term
    Term.of(:file, report.path.basename)
  end

  # |@ rack.path.reading
  #
  # |@summary
  # The result of attempting to read a file or a file system entry.

  # |@ rack.path.reading
  #
  # |@pattern
  # (absent detail_string)
  #
  # |@key detail
  # Tells the reason why reading failed.
  #
  # |@block
  # Appears if the file does not exist or any other OS error occurs while
  # reading it. *detail* should tell the reason.

  # |@ rack.path.reading
  #
  # |@pattern
  # (present content_string)
  #
  # |@key content
  # The content of the file as a string.
  #
  # |@block
  # Appears if the file exists, is readable, and its *content* is valid UTF-8.

  # |@ rack.path.reading
  #
  # |@pattern
  # (present content_blob)
  #
  # |@key content
  # The content of the file as a blob.
  #
  # |@block
  # Appears if the file exists, is readable, but its content does not appear
  # to be UTF-8. That is, the file *content* is treated as an opaque blob.

  def transcribe(report : PathService::ContentReading) : Term
    Term.of(:present, transcribe(report.blob))
  end

  # |@ rack.path.reading
  #
  # |@pattern
  # (digest hash_string ⍊ size_)
  #
  # |@key hash
  # The SHA-256 digest of the file content.
  #
  # |@key size rack.path.size
  # The size of the file.
  #
  # |@block
  # Appears if the file exists, is readable, but is too large to safely load
  # into memory. The cutoff is currently 64 MiB.
  def transcribe(report : PathService::DigestReading) : Term
    Term.of(:digest, report.digest.hexstring, size: transcribe(Bytesize.new(report.bytesize)))
  end

  # FIXME: This isn't a good idea. We must let the user choose to interpret
  # blobs this way if UTF-8.
  def transcribe(blob : Term::Blob) : Term
    if blob.utf8?
      return Term.of(blob.to_string)
    end

    Term.of(blob)
  end

  defrecord Bytesize, value : Int64

  # |@ rack.path.size
  #
  # |@pattern
  # {¦ ±bytes human_string}
  #
  # |@key bytes
  # The size in bytes.
  #
  # |@key human
  # The size as a human-readable string, for example, `"32 MiB"`.
  #
  # |@summary
  # Represents the size of a file or a file system entry.
  def transcribe(bytesize : Bytesize) : Term
    Term.of(bytes: bytesize.value, human: bytesize.value.humanize_bytes)
  end

  def transcribe(response : ResourceService::Present) : Term
    Term.of(:present, transcribe(response.content))
  end

  def transcribe(response : ResourceService::Absent) : Term
    Term.of(:absent, response.detail)
  end
end

# observation

class Ww::Rack::Worldboard
  alias Observation = PathService::Notification | HTTPService::Notification |
                      ResourceResponseChanged | ResourceLost | PathReadingChanged |
                      PathReadingLost | PathReportChanged | PathReportLost | DatabaseUp |
                      DatabaseDn | DatabaseReady | DatabaseLost | DatabaseResult | Spawned | Dismissed |
                      FsUp | FsLost | FsResponse | FsReady | ClientUp | ClientDn | ClientUnavailable |
                      ClientReady | ClientOutboundAccepted | ClientOutboundRejected |
                      ClientInboundAccepted | ClientInboundRejected | ClientRequestCompleted |
                      ClientRequestRejected

  defrecord ResourceResponseChanged, id : EntityId, response : Term
  defrecord ResourceLost, id : EntityId

  defrecord PathReadingChanged, id : EntityId, reading : Term
  defrecord PathReadingLost, id : EntityId

  defrecord PathReportChanged, id : EntityId, report : Term
  defrecord PathReportLost, id : EntityId

  defrecord DatabaseUp, id : EntityId
  defrecord DatabaseReady, id : EntityId
  defrecord DatabaseDn, id : EntityId, detail : String
  defrecord DatabaseLost, id : EntityId
  defrecord DatabaseResult, id : EntityId, stmt : Term, result : Term

  defrecord FsUp, id : EntityId
  defrecord FsReady, id : EntityId
  defrecord FsLost, id : EntityId
  defrecord FsResponse, id : EntityId, command : Term, response : Term

  defrecord Spawned, entity : Entity
  defrecord Dismissed, entity : Entity

  defrecord ClientUp, id : EntityId
  defrecord ClientDn, id : EntityId, detail : String
  defrecord ClientUnavailable, id : EntityId
  defrecord ClientReady, id : EntityId

  defrecord ClientOutboundAccepted, id : EntityId, message : Term
  defrecord ClientOutboundRejected, id : EntityId, message : Term, detail : String

  defrecord ClientInboundAccepted, id : EntityId, message : Term
  defrecord ClientInboundRejected, id : EntityId, detail : String

  defrecord ClientRequestCompleted, id : EntityId, request : Term, response : Term
  defrecord ClientRequestRejected, id : EntityId, request : Term, detail : String
end

# entity

class Ww::Rack::Worldboard
  module Entity
    abstract def id : EntityId
    abstract def pending? : Bool
    abstract def deadline? : Time::Instant?
    abstract def turnover(observations : AtomicQueue) : Entity
    abstract def dismiss : WaitGroup
    abstract def rewrite(observation : Observation) : Entity?
  end

  struct EntityId
    # :nodoc:
    def initialize(@repr : UInt64)
    end

    @@seq = Atomic(UInt64).new(0u64)

    def self.new : EntityId
      new(@@seq.add(1, :relaxed))
    end

    def inspect(io)
      io << "#" << @repr
    end
  end

  # Entity type associated with the `rack.resource` node.
  class ResourceEntity
    include Entity

    alias ControlQueue = BlockingQueue(InvalidateMessage | DismissMessage)

    getter id : EntityId
    getter query : ResourceService::Query
    getter? response : Term?

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @query, @response)
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, query : ResourceService::Query, observations : AtomicQueue) : Nil
      resolver = ResourceService.resolve(query)
      watching0 : NormalPath? = nil

      begin
        loop do
          resn = resolver.poll?.try(&.unwrap)
          if resn.nil?
            # Wait for invalidation or dismissal.
            case msg = control.shift
            in DismissMessage    then return # Closed
            in InvalidateMessage then next   # Retry
            end
          end

          # Request a new promise since the previous one was resolved.
          resolver = ResourceService.resolve(query)

          pass do
            watching1 = nil
            if resn.is_a?(ResourceService::FileQuery)
              next if watching0 == resn.path.parent
              watching1 = resn.path.parent
            end

            # Unsubscribe from the previous path.
            if watching0
              PathMonitorService.delete(watching0)
            end

            # Subscribe to the new path.
            if watching1
              PathMonitorService.add(watching1)
              watching0 = watching1
            end
          end

          # It can fail to find the necessary stuff (e.g. missing font) even
          # during resolution.
          if resn.is_a?(ResourceService::Absent)
            observations << ResourceResponseChanged.new(id, Rack.transcribe(resn))
            next
          end

          responseP = ResourceService.get!(resn)

          loop do
            if response = responseP.poll?
              observations << ResourceResponseChanged.new(id, Rack.transcribe(response.unwrap))
            end

            case msg = control.shift
            in DismissMessage    then return # Closed
            in InvalidateMessage then break  # Retry starting from resolution
            end
          end
        end
      ensure
        # Make sure to unsubscribe if we're subscribed to a path.
        if watching0
          PathMonitorService.delete(watching0)
        end
        observations << ResourceLost.new(id)
      end
    end

    def self.spawn(observations : AtomicQueue(Observation), query : ResourceService::Query) : ResourceEntity
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) ResourceEntity##{id} for #{query.class}") do
        msgloop(id, control, query, observations)
      end

      new(id, control, dismissal, query, response: nil)
    end

    def pending? : Bool
      true # accommodate for exogenous changes
    end

    def deadline? : Time::Instant?
    end

    # NOTE: dismissal is blocking.
    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def turnover(observations : AtomicQueue) : Entity
      self
    end

    # NOTE: We have very coarse-grained knowledge about *query*, so we invalidate
    # quite aggressively.
    def rewrite(observation : PathService::Notification | HTTPService::Notification) : Entity?
      @control << InvalidateMessage.new
      self
    end

    def rewrite(observation : ResourceResponseChanged) : Entity?
      unless @id == observation.id
        return self
      end

      @response = observation.response
      self
    end

    # NOTE: When we have ResourceLost, this means the underlying fiber is already dead,
    # so we don't have to dismiss().
    def rewrite(observation : ResourceLost) : Entity?
      unless @id == observation.id
        return self
      end

      nil # delete entity
    end

    def rewrite(observation : Observation) : Entity?
      self
    end
  end

  # Entity type associated with the *reading* variant of the `rack.path` node.
  class PathReadingEntity
    include Entity

    alias ControlQueue = BlockingQueue(InvalidateMessage | DismissMessage)

    getter id : EntityId
    getter path : NormalPath
    getter? reading : Term?

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @path)
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, path : NormalPath, observations : AtomicQueue) : Nil
      PathMonitorService.add(path.parent)

      begin
        promise = PathService.read(path)

        loop do
          if reading = promise.poll?.try(&.unwrap)
            observations << PathReadingChanged.new(id, Rack.transcribe(reading))
            # Request a new promise since the previous one was resolved.
            promise = PathService.read(path)
          end

          # Wait for invalidation or dismissal.
          case msg = control.shift
          in DismissMessage    then return # Closed
          in InvalidateMessage then next   # Retry
          end
        end
      ensure
        PathMonitorService.delete(path.parent)
        observations << PathReadingLost.new(id)
      end
    end

    def self.spawn(observations : AtomicQueue(Observation), path : NormalPath) : PathReadingEntity
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) PathReadingEntity##{id} for #{path}") do
        msgloop(id, control, path, observations)
      end

      new(id, control, dismissal, path)
    end

    def pending? : Bool
      true # accommodate for exogenous changes
    end

    def deadline? : Time::Instant?
    end

    # NOTE: dismissal is blocking.
    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def turnover(observations : AtomicQueue) : Entity
      self
    end

    def rewrite(observation : PathService::Notification) : Entity?
      unless observation.path.in?(@path, @path.parent)
        return self
      end

      @control << InvalidateMessage.new
      self
    end

    def rewrite(observation : PathReadingChanged) : Entity?
      unless @id == observation.id
        return self
      end

      @reading = observation.reading
      self
    end

    # NOTE: When we have PathReadingLost, this means the underlying fiber is already dead,
    # so we don't have to dismiss().
    def rewrite(observation : PathReadingLost) : Entity?
      unless @id == observation.id
        return self
      end

      nil # delete entity
    end

    def rewrite(observation : Observation) : Entity?
      self
    end
  end

  # Entity type associated with the *report* variant of the `rack.path` node.
  class PathReportEntity
    include Entity

    alias ControlQueue = BlockingQueue(InvalidateMessage | DismissMessage)

    getter id : EntityId
    getter path : NormalPath
    getter? report : Term?

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @path, @report)
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, path : NormalPath, observations : AtomicQueue) : Nil
      PathMonitorService.add(path)

      begin
        promise = PathService.report(path)

        loop do
          if report = promise.poll?.try(&.unwrap)
            observations << PathReportChanged.new(id, Rack.transcribe(report))
            # Request a new promise since the previous one was resolved.
            promise = PathService.report(path)
          end

          # Wait for invalidation or dismissal.
          case msg = control.shift
          in DismissMessage    then return # Closed
          in InvalidateMessage then next   # Retry
          end
        end
      ensure
        PathMonitorService.delete(path)
        observations << PathReportLost.new(id)
      end
    end

    def self.spawn(observations : AtomicQueue(Observation), path : NormalPath) : PathReportEntity
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) PathReportEntity##{id} for #{path}") do
        msgloop(id, control, path, observations)
      end

      new(id, control, dismissal, path, report: nil)
    end

    def pending? : Bool
      true # accommodate for exogenous changes
    end

    def deadline? : Time::Instant?
    end

    # NOTE: dismissal is blocking.
    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def turnover(observations : AtomicQueue) : Entity
      self
    end

    def rewrite(observation : PathService::Notification) : Entity?
      unless @path == observation.path
        return self
      end

      @control << InvalidateMessage.new
      self
    end

    def rewrite(observation : PathReportChanged) : Entity?
      unless @id == observation.id
        return self
      end

      @report = observation.report
      self
    end

    # NOTE: When we have PathReportLost, this means the underlying fiber is already dead,
    # so we don't have to dismiss().
    def rewrite(observation : PathReportLost) : Entity?
      unless @id == observation.id
        return self
      end

      nil # delete entity
    end

    def rewrite(observation : Observation) : Entity?
      self
    end
  end
end

class ::Ww::Rack::Worldboard
  # A generic invalidation notification.
  defrecord InvalidateMessage

  # A generic dismissal notification.
  defrecord DismissMessage

  # :nodoc:
  def initialize(@observations : AtomicQueue(Observation))
    @live = [] of Entity
    @survivors = [] of Entity
    @relays = [] of ServiceBroadcast::QueueId
  end

  def self.new(signal : BlockingSignal) : Worldboard
    observations = AtomicQueue(Observation).new(-> { signal.call })
    new(observations)
  end

  def pending? : Bool
    @live.any?(&.pending?) || @survivors.any?(&.pending?)
  end

  def deadline? : Time::Instant?
    deadline = nil

    {@live, @survivors}.each do |entities|
      entities.each do |entity|
        next unless instant = entity.deadline?
        deadline = deadline ? Math.min(deadline, instant) : instant
      end
    end

    deadline
  end

  # :nodoc:
  def spawn(cls : T.class, *args, **kwargs) : T forall T
    entity = cls.spawn(@observations, *args, **kwargs)
    @survivors << entity
    @observations << Spawned.new(entity)
    entity
  end

  # :nodoc:
  def dismiss(entity : Entity) : WaitGroup
    wg = entity.dismiss
    @observations << Dismissed.new(entity)
    wg
  end

  # :nodoc:
  def single?(cls : T.class, **filter : **Filter) : T? forall T, Filter
    {% unless T < Entity %}
      {% T.raise "expected an Entity class" %}
    {% end %}

    pool = Pf::Kit.stack_array({entity: T, index: UInt32}, 8)

    {@live, @survivors}.zip({true, false}) do |entities, prolong|
      entities.each_with_index do |entity, index|
        next unless entity.is_a?(T)

        {% begin %}
          {% for field, _ in Filter %}
            next unless entity.{{field}} == filter[{{field.symbolize}}]
          {% end %}
        {% end %}

        if prolong
          pool << {entity: entity, index: index.to_u32}
        else
          pool << {entity: entity, index: UInt32::MAX} # mark it's already in survivors
        end
      end
    end

    return unless row = pool.single?

    if row[:index] == UInt32::MAX # already in survivors
      return row[:entity]
    end

    @live.delete_at(row[:index])
    @survivors << row[:entity]
    row[:entity]
  end

  private def update(observation : Observation) : Nil
    deletions = Pf::Kit.stack_array(Int32)

    @live.each_with_index do |entity, index|
      successor = entity.rewrite(observation)
      next if successor.same?(entity)

      if successor.nil?
        deletions << index
        next
      end

      @live[index] = successor
    end

    deletions.reverse_each do |index|
      @live.delete_at(index)
    end
  end

  struct Access
    # :nodoc:
    def initialize(@worldboard : Worldboard, @observations : Deque(Worldboard::Observation))
    end

    # Returns pending observations of any of the given types with fields
    # matching *filter*.
    def observations(*cls : *Ts, **filter : **Filter) forall Ts, Filter
      {% begin %}
        matches = Pf::Kit.stack_array(Union({{(0...Ts.size).map { |i| Ts[i].instance }.splat}}), 8)

        @observations.each do |observation|
          matched = false

          {% for type in Ts %}
            pass do
              next unless observation.is_a?({{type.instance}}) # Ts is a tuple of .classes
              {% for field, _ in Filter %}
                next unless observation.{{field}} == filter[{{field.symbolize}}]
              {% end %}

              matches << observation
              matched = true
            end

            next if matched
          {% end %}
        end

        matches.to_unsafe_readonly_slice!
      {% end %}
    end

    def observation?(*cls, **filter)
      observations(*cls, **filter).single?
    end

    def spawn(cls : T.class, *args, **kwargs) : T forall T
      @worldboard.spawn(cls, *args, **kwargs)
    end

    def single?(cls : T.class, **filter) : T? forall T
      @worldboard.single?(cls, **filter)
    end
  end

  def step(& : Access ->) : Nil
    assert @survivors.empty?

    if @relays.empty?
      assert @live.empty?
      boot
    end

    observations = @observations.swap
    observations.each { |observation| update(observation) }

    yield Access.new(self, observations)

    turnover
  end

  # Sweeps unreachable entities. Waits until all such entities terminate.
  private def turnover : Nil
    @live.map { |entity| dismiss(entity) }.each(&.wait)
    @live.clear
    @live, @survivors = @survivors, @live
    @live.map!(&.turnover(@observations))
  end

  # Launches auxiliary fibers associated with Worldboard itself (not with any entity).
  private def boot : Nil
    assert @relays.empty?

    queue_ids = BlockingQueue(ServiceBroadcast::QueueId).new

    spawn(name: "(Worldboard) Path invalidation relay") do
      PathService.listen(queue_ids) do |notification|
        @observations << notification
      end
    end

    spawn(name: "(Worldboard) HTTP invalidation relay") do
      HTTPService.listen(queue_ids) do |notification|
        @observations << notification
      end
    end

    @relays << queue_ids.shift
    @relays << queue_ids.shift
  end

  # Performs the shutdown routine. Reusing the same worldboard after shutdown
  # is safe: the worldboard will "boot" again during `step`.
  def shutdown : Nil
    @live.map { |entity| dismiss(entity) }.each(&.wait)
    @live.clear

    @survivors.map { |entity| dismiss(entity) }.each(&.wait)
    @survivors.clear

    wg = WaitGroup.new(@relays.size)
    @relays.each do |relay|
      PathService.broadcast(StopListening.new(relay, wg))
      HTTPService.broadcast(StopListening.new(relay, wg))
    end
    @relays.clear
    wg.wait

    @observations.clear
  end
end

lib LibSQLite3
  fun column_decltype = sqlite3_column_decltype(stmt : Statement, iCol : Int32) : UInt8*
end

class SQLite3::ResultSet
  def column_decltype?(index) : String?
    result = LibSQLite3.column_decltype(sqlite3_statement, index)
    result.null? ? nil : String.new(result)
  end
end

class Ww::Rack::Worldboard
  class DatabaseMachine
    include Entity

    alias ControlQueue = BlockingQueue(StmtBatch | DismissMessage)

    defrecord StmtBatch, stmts : Set(Term)

    alias State = Up | Dn | Starting | Busy

    defrecord Up
    defrecord Dn, detail : String
    defrecord Starting
    defrecord Busy

    getter id : EntityId
    getter uri : URI
    getter state : State

    # :nodoc:
    def initialize(@id : EntityId, @uri, @control : ControlQueue, @dismissal : WaitGroup)
      @state = Starting.new
    end

    private def self.msgloop(id : EntityId, uri : URI, control : ControlQueue, observations : AtomicQueue) : Nil
      begin
        db = DB.open(uri)
      rescue e : DB::Error | ArgumentError
        observations << DatabaseDn.new(id, e.message || "internal error") # (keeps database, doesn't reconnect)
        return
      end

      observations << DatabaseUp.new(id)

      begin
        begin
          loop do
            case msg = control.shift
            in StmtBatch
              msg.stmts.each do |stmt|
                execute(id, db, stmt, observations)
              end

              observations << DatabaseReady.new(id)
            in DismissMessage
              return # Closed
            end
          end
        rescue e : DB::Error | ArgumentError
        end

        observations << DatabaseLost.new(id) # (removes database, possibly reconnects)
      rescue e : Exception
        observations << DatabaseDn.new(id, e.message || "internal error") # (keeps database, doesn't reconnect)
      ensure
        db.close rescue nil
      end
    end

    alias Stmt = Exec | Query

    defrecord Exec, sql : String, args : Slice(DB::Any)
    defrecord Query, sql : String, args : Slice(DB::Any)

    # Attempts to recognize a database statement in *term*.
    private def self.stmt?(term : Term) : Stmt?
      Term.case(term) do
        # |@ rack.db.stmt
        #
        # |@pattern
        # (exec sql_string args_*)
        #
        # |@key sql
        # The SQL string to execute.
        #
        # |@key args
        # Values for each "blank" in the SQL string.
        #
        # |@block
        # Executes an SQL statement.
        #
        # |@example
        # ```wwml
        # ;; SQLite
        # (exec "insert into people values (?, ?)" "Jane Doe" 36)
        # ```
        matchpi %{(exec sql_string rest_*)}, sql: String do
          Exec.new(sql, transcribe(rest.items))
        end

        # |@ rack.db.stmt
        #
        # |@pattern
        # (query sql_string args_*)
        #
        # |@key sql
        # The SQL string to execute.
        #
        # |@key args
        # Values for each "blank" in the SQL string.
        #
        # |@block
        # Executes an SQL query.
        #
        # |@example
        # ```wwml
        # ;; SQLite
        # (query "select name, age from people where age > ?" 36)
        # ```
        matchpi %{(query sql_string rest_*)}, sql: String do
          Query.new(sql, transcribe(rest.items))
        end

        otherwise { }
      end
    end

    private def self.transcribe(terms : Enumerable(Term)) : Slice(DB::Any)
      terms.to_readonly_slice { |term| transcribe(term) }
    end

    # Converts `Term` to `DB::Any`.
    private def self.transcribe(term : Term) : DB::Any
      result = Term.case(term) do
        matchpi %{_string} { term.to(String) }
        matchpi %{_boolean} { term.to(Bool) }
        matchpi %{(%number i32)} { term.to(Int32) }
        matchpi %{(%number i64)} { term.to(Int64) }

        matchpi %{_number} do
          n = term.as_n
          continue unless n.approx?

          # There's little point going through Float64 as well because we store
          # approx as Float32 so there's no more "precision" or anything to gain.
          n.to(Float32)
        end

        matchpi %{_blob} do
          term.as_blob.to_slice
        end

        otherwise do
          ML.compact(term) # Fallback
        end
      end

      result.as(DB::Any)
    end

    # WARNING: mutates (advances through) *rs*.
    private def self.transcribe(object rs : DB::ResultSet) : Term
      result = Term::Dict.build do |commit|
        (0...rs.column_count).each do |index|
          # Column names in databases are predominantly symbolic in nature. Whitespace is
          # rarely found and discouraged by all databases that I know. "Strange characters"
          # are, too. So we use the symbol type here for key.
          key = Term.of(Term::Sym.new(rs.column_name(index)))

          raw_value = rs.read
          # A hack to get booleans out of SQLite
          if rs.responds_to?(:column_decltype?)
            case rs.column_decltype?(index)
            when "boolean"
              if raw_value.is_a?(Int64)
                raw_value = raw_value != 0 # Convert it to Bool
              end
            end
          end

          value = Term.of(raw_value)

          commit.with(key, value)
        end
      end

      Term.of(result)
    end

    private def self.transcribe?(object : DB::Any) : Term?
      # Term.of handles all members of DB::Any.
      Term.of(object)
    end

    private def self.execute(id : EntityId, db : DB::Database, stmtQ : Term, observations : AtomicQueue) : Nil
      if stmt = stmt?(stmtQ)
        result = execute(db, stmt)
      end
      result ||= Term.of(:err, "unrecognized statement")

      observations << DatabaseResult.new(id, stmtQ, result)
    end

    # Runs *stmt* against *db*. Blocks until completion.
    private def self.execute(db : DB::Database, stmt : Exec) : Term
      result = db.exec(stmt.sql, args: stmt.args)

      Term.of(:ok, result.rows_affected)
    rescue e : DB::Error | SQLite3::Exception
      Term.of(:err, e.message || "internal error")
    end

    # :ditto:
    private def self.execute(db : DB::Database, stmt : Query) : Term
      rows = Term::Dict.build do |commit|
        commit << :ok

        db.query(stmt.sql, args: stmt.args) do |rs|
          rs.each do
            commit << transcribe(rs)
          end
        end
      end

      Term.of(rows)
    rescue e : DB::Error | SQLite3::Exception
      Term.of(:err, e.message || "internal error")
    end

    def self.spawn(observations : AtomicQueue(Observation), uri : URI) : DatabaseMachine
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) DatabaseMachine(#{uri})") do
        msgloop(id, uri, control, observations)
      end

      new(id, uri, control, dismissal)
    end

    def readout : Term
      case @state
      in Up       then Term.of(:up)
      in Dn       then Term.of(:dn)
      in Busy     then Term.of(:busy)
      in Starting then Term.of(:starting)
      end
    end

    # `db` nodes don't generally prevent the circuit from terminating.
    def pending? : Bool
      !@state.is_a?(Up)
    end

    def deadline? : Time::Instant?
    end

    # NOTE: dismissal is blocking.
    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def turnover(observations : AtomicQueue) : Entity
      self
    end

    def rewrite(observation : DatabaseUp) : Entity?
      unless @id == observation.id
        return self
      end

      @state = Up.new
      self
    end

    def rewrite(observation : DatabaseDn) : Entity?
      unless @id == observation.id
        return self
      end

      @state = Dn.new(observation.detail)
      self
    end

    # NOTE: When we have DatabaseLost, this means the underlying fiber is already dead,
    # so we don't have to dismiss().
    def rewrite(observation : DatabaseLost) : Entity?
      unless @id == observation.id
        return self
      end

      nil # delete entity
    end

    def rewrite(observation : DatabaseReady) : Entity?
      return self unless @id == observation.id

      @state = Up.new
      self
    end

    def rewrite(observation : Observation) : Entity?
      self
    end

    def step(stmts : Set(Term)) : Nil
      return if stmts.empty?
      return unless @state.is_a?(Up)

      @control << StmtBatch.new(stmts)
      @state = Busy.new
    end
  end
end

class ::Ww::Rack::Worldboard
  class FsMachine
    include Entity

    alias ControlQueue = BlockingQueue(CommandBatch | DismissMessage)

    defrecord CommandBatch, commands : Set(Term)

    alias State = Up | Starting | Busy

    defrecord Starting
    defrecord Up
    defrecord Busy

    getter id : EntityId
    getter state : State

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup)
      @state = Starting.new
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, observations : AtomicQueue) : Nil
      observations << FsUp.new(id)

      begin
        loop do
          case msg = control.shift
          in DismissMessage
            return # Closed
          in CommandBatch
            msg.commands.each do |commandQ|
              response = Err.new("invalid command")
              if command = command?(commandQ)
                response = execute(command)
              end

              observations << FsResponse.new(id, commandQ, transcribe(response))
            end

            observations << FsReady.new(id)
          end
        end
      ensure
        observations << FsLost.new(id)
      end
    end

    alias Command = CreateFile | CreateDir | CreateDirIfMissing | DeleteFile | DeleteFileIfExists |
                    DeleteDir | DeleteDirIfExists | Move | CreateTmpFile | OverwriteFile | AppendFile |
                    ReadTextFile | ReadBinaryFile

    defrecord CreateFile, path : NormalPath
    defrecord CreateDir, path : NormalPath
    defrecord CreateDirIfMissing, path : NormalPath
    defrecord DeleteFile, path : NormalPath
    defrecord DeleteFileIfExists, path : NormalPath
    defrecord DeleteDir, path : NormalPath, recursive : Bool
    defrecord DeleteDirIfExists, path : NormalPath, recursive : Bool
    defrecord Move, src : NormalPath, dst : NormalPath
    defrecord CreateTmpFile, parent : NormalPath
    defrecord OverwriteFile, path : NormalPath, content : Term::Str | Term::Blob
    defrecord AppendFile, path : NormalPath, content : Term::Str | Term::Blob
    defrecord ReadTextFile, path : NormalPath
    defrecord ReadBinaryFile, path : NormalPath

    def self.command?(term : Term) : Command?
      # |@ rack.fs.command
      #
      # |@summary
      # Commands to the file system.
      Term.case(term) do
        # |@ rack.fs.command
        #
        # |@pattern
        # [create file path_string]
        #
        # |@block
        # Creates a file at *path* if missing. This works like the shell
        # command `touch`.
        matchpi %{[create file path_string]}, path: NormalPath do
          CreateFile.new(path)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [create dir path_string]
        #
        # |@block
        # Creates a directory at *path*. Fails if *path* exists. This works
        # like the shell command `mkdir`.
        matchpi %{[create dir path_string]}, path: NormalPath do
          CreateDir.new(path)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [create dir if missing path_string]
        #
        # |@block
        # Creates a directory at *path* if it is missing.
        matchpi %{[create dir if missing path_string]}, path: NormalPath do
          CreateDirIfMissing.new(path)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [delete file path_string]
        #
        # |@block
        # Removes the file at *path*. Fails if *path* does not exist or is
        # a directory.
        matchpi %{[delete file path_string]}, path: NormalPath do
          DeleteFile.new(path)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [delete file if exists path_string]
        #
        # |@block
        # Removes the file at *path* if present. Fails if *path* is a directory.
        matchpi %{[delete file if exists path_string]}, path: NormalPath do
          DeleteFileIfExists.new(path)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # (delete dir path_string ⍊ recursive⋮ false)
        #
        # |@key recursive
        # Whether to delete recursively (e.g. `rm` vs. `rm -r`). If `false`, fails
        # if *path* is a nonempty directory.
        #
        # |@block
        # Removes the directory at *path*. Fails if *path* does not exist or is a file.
        matchpi %{(delete dir path_string ⍊ recursive⋮ false)}, path: NormalPath do
          DeleteDir.new(path, recursive.true?)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # (delete dir if exists path_string ⍊ recursive⋮ false)
        #
        # |@key recursive
        # Whether to delete recursively (e.g. `rm` vs. `rm -r`). If `false`, fails
        # if *path* is a nonempty directory.
        #
        # |@block
        # Removes the directory at *path* if present. Fails if *path* is a file.
        matchpi %{(delete dir if exists path_string ⍊ recursive⋮ false)}, path: NormalPath do
          DeleteDirIfExists.new(path, recursive.true?)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [move src_string to dst_string]
        #
        # |@block
        # Moves a file system entry from a source path *src* to a destination path
        # *dst*. If *dst* is on another device, *src* is copied to *dst* and removed.
        matchpi %{[move src_string to dst_string]}, src: NormalPath, dst: NormalPath do
          Move.new(src, dst)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [create temporary file in parent_string]
        #
        # |@key parent
        # Path to the directory where the temporary file should be created.
        #
        # |@block
        # Creates a temporary file in the given *parent* directory. Its name can
        # be retrieved from the `rack.fs.response` (`present`). You are responsible
        # for eventually removing it.
        matchpi %{[create temporary file in parent_string]}, parent: NormalPath do
          CreateTmpFile.new(parent)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [overwrite file path_string content_blob]
        # [overwrite file path_string content_string]
        #
        # |@block
        # Overwrites the contents of the file at *path* with *content*. The file
        # will be created if missing.
        matchpi %{[overwrite file path_string content_]}, path: NormalPath do |content|
          continue unless content = content.as_s? || content.as_blob?

          OverwriteFile.new(path, content)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [append to file path_string content_blob]
        # [append to file path_string content_string]
        #
        # |@block
        # Appends *content* to the file at *path*. The file will be created
        # if missing.
        matchpi %{[append to file path_string content_]}, path: NormalPath do |content|
          continue unless content = content.as_s? || content.as_blob?

          AppendFile.new(path, content)
        end

        # |@ rack.fs.command
        #
        # |@pattern
        # [read text file path_string]
        # [read binary file path_string]
        #
        # |@block
        # Reads the content of the file at *path* if it exists. The result is a string
        # for `text` files (encoded using UTF-8; an error otherwise), and a blob
        # for `binary` files.

        matchpi %{[read text file path_string]}, path: NormalPath do
          ReadTextFile.new(path)
        end

        matchpi %{[read binary file path_string]}, path: NormalPath do
          ReadBinaryFile.new(path)
        end

        otherwise { }
      end
    end

    alias Response = Present | Absent | Moved | Read | Wrote | Err

    defrecord Present, path : NormalPath
    defrecord Absent, path : NormalPath
    defrecord Moved, src : NormalPath, dst : NormalPath
    defrecord Read, path : NormalPath, content : Term::Str | Term::Blob
    defrecord Wrote, path : NormalPath
    defrecord Err, detail : String

    def self.transcribe(response : Response) : Term
      # |@ rack.fs.response
      #
      # |@summary
      # The possible responses to a command.
      case response
      in Present
        # |@ rack.fs.response
        #
        # |@pattern
        # (ok (present path_string))
        #
        # |@block
        # Confirms that an action was carried out after which *path* was
        # observed present.
        Term.of(:ok, {:present, response.path})
      in Absent
        # |@ rack.fs.response
        #
        # |@pattern
        # (ok (absent path_string))
        #
        # |@block
        # Confirms that an action was carried out after which *path* was
        # observed absent.
        Term.of(:ok, {:absent, response.path})
      in Read
        # |@ rack.fs.response
        #
        # |@pattern
        # (ok (read path_string content_string))
        # (ok (read path_string content_blob))
        #
        # |@block
        # Shows the content of the file at *path* at some indeterminate point
        # in the past.
        Term.of(:ok, {:read, response.path, response.content})
      in Wrote
        # |@ rack.fs.response
        #
        # |@pattern
        # (ok (wrote path_string))
        #
        # |@block
        # Confirms that an action was carried out after which the content
        # of the file at *path* changed.
        Term.of(:ok, {:wrote, response.path})
      in Moved
        # |@ rack.fs.response
        #
        # |@pattern
        # (ok (moved src_string dst_string))
        #
        # |@block
        # Confirms that the file system entry at *src* was moved to *dst*.
        Term.of(:ok, {:moved, response.src, response.dst})
      in Err
        # |@ rack.fs.response
        #
        # |@pattern
        # (err detail_string)
        #
        # |@block
        # Signals that an error occurred while performing a request. *detail*
        # explains the reason.
        Term.of(:err, response.detail)
      end
    end

    def self.execute(command : CreateFile) : Response
      FileUtils.touch(command.path.unwrap)
      Present.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : CreateDir) : Response
      FileUtils.mkdir(command.path.unwrap)
      Present.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : CreateDirIfMissing) : Response
      FileUtils.mkdir(command.path.unwrap)
      Present.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : DeleteFile) : Response
      FileUtils.rm(command.path.unwrap)
      Absent.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : DeleteFileIfExists) : Response
      FileUtils.rm_f(command.path.unwrap)
      Absent.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : DeleteDir) : Response
      if command.recursive
        FileUtils.rm_r(command.path.unwrap)
      else
        FileUtils.rmdir(command.path.unwrap)
      end

      Absent.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : DeleteDirIfExists) : Response
      begin
        if command.recursive
          FileUtils.rm_r(command.path.unwrap)
        else
          FileUtils.rmdir(command.path.unwrap)
        end
      rescue File::NotFoundError
      end

      Absent.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : Move) : Response
      FileUtils.mv(command.src.unwrap, command.dst.unwrap)
      Moved.new(command.src, command.dst)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : CreateTmpFile) : Response
      name = File.tempname(prefix: "ww", suffix: nil, dir: command.parent.unwrap.to_s)
      File.touch(name)
      Present.new(NormalPath[command.parent / name])
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : OverwriteFile) : Response
      case content = command.content
      in Term::Str # Assume UTF-8 / text
        File.write(command.path.unwrap, content.to(String), mode: "w")
      in Term::Blob # Assume binary data
        File.open(command.path.unwrap, mode: "wb", &.write(content.to_slice))
      end

      Wrote.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : AppendFile) : Response
      case content = command.content
      in Term::Str # Assume UTF-8 / text
        File.write(command.path.unwrap, content.to(String), mode: "a")
      in Term::Blob # Assume binary data
        File.open(command.path.unwrap, mode: "ab", &.write(content.to_slice))
      end

      Wrote.new(command.path)
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : ReadTextFile) : Response
      File.open(command.path.unwrap, "r") do |src|
        Read.new(command.path, Term[src.gets_to_end])
      end
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.execute(command : ReadBinaryFile) : Response
      File.open(command.path.unwrap, "r") do |src|
        content = Term::Blob.build do |dst|
          IO.copy(src, dst)
        end

        Read.new(command.path, Term[content])
      end
    rescue e : File::Error | IO::Error
      Err.new(e.message || "internal error")
    end

    def self.spawn(observations : AtomicQueue(Observation)) : FsMachine
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) FsMachine##{id}") do
        msgloop(id, control, observations)
      end

      new(id, control, dismissal)
    end

    def readout : Term
      case @state
      in Up       then Term.of(:up)
      in Busy     then Term.of(:busy)
      in Starting then Term.of(:starting)
      end
    end

    def pending? : Bool
      !@state.is_a?(Up)
    end

    def deadline? : Time::Instant?
    end

    # NOTE: dismissal is blocking.
    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def turnover(observations : AtomicQueue) : Entity
      self
    end

    def rewrite(observation : FsUp) : Entity?
      return self unless @id == observation.id

      @state = Up.new
      self
    end

    def rewrite(observation : FsReady) : Entity?
      return self unless @id == observation.id

      @state = Up.new
      self
    end

    def rewrite(observation : Observation) : Entity?
      self
    end

    def step(commands : Set(Term)) : Nil
      return if commands.empty?
      return unless @state.is_a?(Up)

      @control << CommandBatch.new(commands)
      @state = Busy.new
    end
  end
end

# net

module ::Ww::Rack::Net
  extend self

  # Recognizes a network host *term*.
  def host?(term : Term) : String?
    # |@ rack.[network].host
    #
    # |@summary
    # Description of a server or client host.
    Term.case(term) do
      # |@ rack.[network].host
      #
      # |@pattern
      # local
      #
      # |@block
      # Shorthand for `"127.0.0.1"`.
      matchpi %{local} do
        "127.0.0.1"
      end

      # |@ rack.[network].host
      #
      # |@pattern
      # public
      #
      # |@block
      # Shorthand for `"0.0.0.0"`.
      matchpi %{public} do
        "0.0.0.0"
      end

      # |@ rack.[network].host
      #
      # |@pattern
      # _string
      #
      # |@block
      # A generic host string, e.g., `"1.2.3.4"` or `"example.org"`.
      matchpi %{_string} do
        term.to(String)
      end

      otherwise { }
    end
  end

  alias Link = HandoffLink | StreamLink

  defrecord HandoffLink
  defrecord StreamLink

  # Recognizes a network link *term*.
  def link?(term : Term) : Link?
    # |@ rack.[network].link
    #
    # |@summary
    # The available modes of link.
    #
    # |@block
    # *link* determines how individual payloads are transmitted over
    # the selected transport (WebSockets, TCP, etc.)
    Term.case(term) do
      # |@ rack.[network].link
      #
      # |@pattern
      # handoff
      #
      # |@block
      # Uses the *handoff protocol* to transmit the payload.
      #
      # `link: handoff` is more reliable than `stream`, and interacts well with
      # the semantics of Rack. You can imagine `stream` as a "firehose" for
      # messages, and `handoff` as a careful message exchange procedure where
      # each party makes sure the message arrived intact (on the application side,
      # not on TCP side!) before destroying it on its end.
      #
      # That is, for instance, a client's outbox is not emptied until the message
      # crosses over to the other side *with the other side confirming that*. This
      # provides a natural kind of backpressure, *on the level of Rack*. Nor are
      # messages *sent* until the other side tells us its ingoing message cell
      # is empty.
      #
      # The main drawback of `link: handoff` is that it includes control overhead,
      # may involve round-trips and may even send (part of) the payload just for
      # it to be declined by the other side (although the last point should be
      # rare in practice).
      #
      # ### The handoff protocol
      #
      # TODO: Documentation
      matchpi %{handoff} do
        HandoffLink.new
      end

      # |@ rack.[network].link
      #
      # |@pattern
      # stream
      #
      # |@block
      # Direct passthrough of the payload to the underlying transport.
      #
      # - No application-level backpressure (senders do not care about receivers).
      # - Message sends are confirmed locally (senders do not care about acknowledgement
      #   or feedback about the message they sent from receivers).
      #
      # More importantly, with `link: stream`, there is a window of time when the message
      # is neither on the sender's side nor on the receiver's side -- it is "in the wire". If
      # anything happens to the connection while a message is travelling in the wire, the message
      # is lost. So you wouldn't want to e.g. transfer money between peers with `link: stream`.
      matchpi %{stream} do
        StreamLink.new
      end

      otherwise { }
    end
  end

  alias Key = Term | EdgeKey

  defrecord EdgeKey, edge : Term

  # Recognizes a network entity key *term*.
  def key?(term : Term) : Key?
    # |@ rack.[network].key
    #
    # |@summary
    # The `key` accepted by all client and server transports.
    #
    # |@block
    # By default, all clients and servers with the same transport (same by
    # value; equal) will share the same underlying connection, or the same
    # underlying HTTP/socket server, regardless of where they are in the circuit
    # or how many of them there are.
    #
    # This may come as a strange design choice. But the opposite choice -- to make
    # all nodes be separate connections or servers -- is also not a very good one,
    # in particular because nodes have no identity beyond content identity,
    # i.e., transport.
    #
    # This is particularly relevant for clients. If you have, say, a hundred
    # components, and each for some reason wants access to an HTTP client,
    # instead of doing complex routing to a single HTTP client, you can just
    # give each component its own HTTP client node. If they share the same key
    # (and they do share the same default `master` key if you don't change
    # it explicitly) -- if they share the same key, then the same connection
    # will be used for all of them.
    #
    # What is said above applies to servers, too; a server's transport can also
    # have a `key: _`. But this is more of a rarity; it's not often that you put
    # a server inside each button, say (whereas it would make sense to put a client in
    # each button, if e.g. the buttons are responsible for sending requests).
    #
    # |@example
    # Consider this circuit:
    #
    # ```wwml
    # (module {}
    #   (cell @in)
    #   (cell @out)
    #   (client (@in -> (ws local 5000) -> @out)))
    #
    # (module {}
    #   (cell @in)
    #   (cell @out)
    #   (client (@in -> (ws local 5000) -> @out)))
    # ```
    #
    # It can be rewritten more explicitly as:
    #
    # ```wwml
    # (module {}
    #   (cell @in)
    #   (cell @out)
    #   (client (@in -> (ws local 5000 key: master) -> @out)))
    #
    # (module {}
    #   (cell @in)
    #   (cell @out)
    #   (client (@in -> (ws local 5000 key: master) -> @out)))
    # ```
    #
    # Notice how both clients share the same key, `master`. Therefore, they are
    # currently "views" of the same underlying WebSocket. Whenever the WebSocket
    # receives anything, all `@out` cells of its "views" are going to be populated.
    #
    # In order to create a different connection for each client node, you should
    # set the *key* pair to a suitable key (e.g. a random number or a UUID).
    #
    # ```wwml
    # (module {}
    #   (cell @in)
    #   (cell @out)
    #   (client (@in -> (ws local 5000 key: "Alice's connection") -> @out)))
    #
    # (module {}
    #   (cell @in)
    #   (cell @out)
    #   (client (@in -> (ws local 5000 key: "Bob's connection") -> @out)))
    # ```
    #
    # The key can be a `rack.[edge]`:
    #
    # ```wwml
    # (cell @id "Alice's connection")
    # (cell @in)
    # (cell @out)
    # (client (@in -> (ws local 5000 key: @id) -> @out))
    # ```
    #
    # This is particularly useful when you already have an id in a cell (such as in
    # client devices of a `rack.server`), or when you can extract one from a cell
    # (e.g. using the `rack.part` node).
    #
    # If there are zero or more than one cells at the edge, or if the cell is empty,
    # the entire transport is invalidated. The client (and the underlying connection)
    # are not started until the key is known.

    Term.edge?(term) ? EdgeKey.new(term) : term
  end
end

# net/client

module ::Ww::Rack::Net
  # Representation of the `rack.client` (network client) node, with a socket transport.
  class SocketClient
    include IGnd

    getter original : Term
    getter encoder : Format::Encoder
    getter transport : Transport
    getter decoder : Format::Decoder
    getter policy : Format::Policy

    def initialize(@original, @encoder, @transport, @decoder, @policy)
    end

    def self.signature : NodeSignature
      NodeSignature::SigNetClient
    end

    defrecord Submission,
      client : NodeRef(SocketClient),
      message : Place::Occupied?,
      replies : Place::Occupied?

    def self.advance(epoch : ContextEpoch, hg : Hypergraph, txns : Array(Txn)) : Nil
      overview = {} of Worldboard::ClientMachine => Array(Submission)
      overview.compare_by_identity

      hg.each(SocketClient) do |client|
        node = client.node

        case transport = node.transport
        in Net::SocketClient::TcpTransport
          conn = Worldboard::TcpConn.new(transport.host, transport.port)
        in Net::SocketClient::UnixTransport
          conn = Worldboard::UnixConn.new(transport.path)
        in Net::SocketClient::WsTransport
          conn = Worldboard::WsConn.new(transport.host, transport.port, transport.path)
        in Net::SocketClient::WssTransport
          conn = Worldboard::WssConn.new(transport.host, transport.port, transport.path)
        end

        case key = transport.key
        in Term
        in Net::EdgeKey
          next unless key = hg.occupied_place?(client.addr, key.edge).try(&.value)
        end

        spec = Worldboard::SocketSpec.new(conn, key, transport.renew, node.encoder, node.decoder)

        case transport.link
        in Net::HandoffLink
          machine = epoch.worldboard.single?(Worldboard::HandoffClientMachine, spec: spec)
          machine ||= epoch.worldboard.spawn(Worldboard::HandoffClientMachine, spec)
        in Net::StreamLink
          machine = epoch.worldboard.single?(Worldboard::StreamClientMachine, spec: spec)
          machine ||= epoch.worldboard.spawn(Worldboard::StreamClientMachine, spec)
        end

        message = hg.occupied_place?(client.addr, node.encoder.edge)
        replies = hg.occupied_place?(client.addr, node.decoder.edge)

        submissions = overview.put_if_absent(machine) { [] of Submission }
        submission = Submission.new(client, message, replies)
        submissions << submission
      end

      overview.each do |machine, submissions|
        observations = epoch.worldboard.observations(
          Worldboard::ClientInboundAccepted,
          Worldboard::ClientInboundRejected,
          Worldboard::ClientOutboundAccepted,
          Worldboard::ClientOutboundRejected,
          id: machine.id,
        )

        messages = Set(Term).new
        outstanding_messages = Set(Term).new

        submissions.each do |submission|
          next unless message = submission.message

          messages << message.value

          handled = observations.any? do |observation|
            next unless observation.is_a?(Worldboard::ClientOutboundAccepted) || observation.is_a?(Worldboard::ClientOutboundRejected)
            next unless observation.message == message.value
            true
          end

          next if handled

          outstanding_messages << message.value
        end

        machine.step(messages, outstanding_messages)

        submissions.each do |submission|
          itxn = Rack.txn
          otxn = Rack.txn
          outputs = [] of Term
          readout = machine.readout

          # Prepare *outputs*, the inbound message array.
          observations.each do |observation|
            case observation
            when Worldboard::ClientInboundAccepted
              case submission.client.node.policy
              in .clog?, .discard?, .close?
                outputs << observation.message
              in .wrap?
                outputs << Term.of(:ok, observation.message)
              end
            when Worldboard::ClientInboundRejected
              case submission.client.node.policy
              in .discard?
              in .clog?, .close?
                # Change the readout of this specific `client` node to close it. Others
                # aren't going to be affected.
                readout = Term.of(:dn, observation.detail)
              in .wrap?
                outputs << Term.of(:err, observation.detail)
              end
            end
          end

          # Prepare the input (message) transaction.
          pass do
            next unless message = submission.message

            observation = observations.find do |observation|
              case observation
              when Worldboard::ClientOutboundAccepted,
                   Worldboard::ClientOutboundRejected
                observation.message == message.value
              end
            end

            case observation
            when Nil
            when Worldboard::ClientOutboundAccepted
              itxn = message.write(Term.rep)
            when Worldboard::ClientOutboundRejected
              case submission.client.node.policy
              in .clog?
              in .discard?
                itxn = message.write(Term.rep)
              in .wrap?
                outputs << Term.of(:err, observation.detail)
              in .close?
                # Change the readout of this specific `client` node to close it. Others
                # aren't going to be affected.
                readout = Term.of(:dn, observation.detail)
              end
            end
          end

          # Prepare the output (replies queue) transaction.
          pass do
            next unless replies = submission.replies
            next unless replyq = replies.value.as_d?

            replyq = replyq.transaction(&.concat(outputs))
            otxn = replies.write(Term.rep_of(replyq))
          end

          txns << Rack.txn(Rack.txn(submission.client, {2, readout}), itxn, otxn)
        end
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield @encoder.edge
      yield @decoder.edge

      case key = @transport.key
      in Term
      in EdgeKey then yield key.edge
      end
    end
  end

  # Representation of the `rack.client` (network client) node, with an HTTP transport.
  class HttpClient
    include IGnd

    getter original : Term
    getter encoder : Format::Encoder
    getter transport : Transport
    getter decoder : Format::Decoder
    getter policy : Format::Policy

    def initialize(@original, @encoder, @transport, @decoder, @policy)
    end

    def self.signature : NodeSignature
      NodeSignature::SigNetClient
    end

    def self.advance(epoch : ContextEpoch, hg : Hypergraph, txns : Array(Txn)) : Nil
      overview = {} of Worldboard::HttpClientMachine => Array(Net::HttpSubmission::Any)
      overview.compare_by_identity

      hg.each(HttpClient) do |client|
        node = client.node

        case transport = node.transport
        in Net::HttpClient::HttpTransport
          conn = Worldboard::HttpConn.new(transport.host, transport.port)
        in Net::HttpClient::HttpsTransport
          conn = Worldboard::HttpsConn.new(transport.host, transport.port)
        end

        case key = transport.key
        in Term
        in Net::EdgeKey
          next unless key = hg.occupied_place?(client.addr, key.edge).try(&.value)
        end

        spec = Worldboard::HttpSpec.new(conn, key, node.encoder.format, node.decoder.format)

        machine = epoch.worldboard.single?(Worldboard::HttpClientMachine, spec: spec)
        machine ||= epoch.worldboard.spawn(Worldboard::HttpClientMachine, spec)

        submissions = overview.put_if_absent(machine) { [] of Net::HttpSubmission::Any }

        submission = pass do
          next unless request = hg.occupied_place?(client.addr, node.encoder.edge)
          next unless response = hg.empty_place?(client.addr, node.decoder.edge)

          Net::HttpSubmission::Some.new(client, request, response)
        end
        submission ||= Net::HttpSubmission::None.new(client)

        submissions << submission
      end

      overview.each do |machine, submissions|
        observations = epoch.worldboard.observations(
          Worldboard::ClientRequestCompleted,
          Worldboard::ClientRequestRejected,
          id: machine.id,
        )

        requests = Set(Term).new
        outstanding_requests = Set(Term).new

        submissions.each do |submission|
          next unless submission.is_a?(Net::HttpSubmission::Some)

          requests << submission.request.value
          next if observations.any? { |observation| observation.request == submission.request.value }

          outstanding_requests << submission.request.value
        end

        machine.step(requests, outstanding_requests)

        submissions.each do |submission|
          readout = machine.readout

          reply = Rack.txn

          pass do
            next unless submission.is_a?(Net::HttpSubmission::Some)
            next unless observation = observations.find { |observation| observation.request == submission.request.value }

            case observation
            in Worldboard::ClientRequestCompleted
              # Happy path
              case submission.client.node.policy
              in .clog?, .discard?, .close?
                reply = Rack.txn(
                  submission.request.write(Term.rep),
                  submission.response.write(Term.rep(observation.response)),
                )
              in .wrap?
                reply = Rack.txn(
                  submission.request.write(Term.rep),
                  submission.response.write(Term.rep(Term.of(:ok, observation.response))),
                )
              end
            in Worldboard::ClientRequestRejected
              # Sad path
              case submission.client.node.policy
              in .clog?
              in .discard?
                reply = Rack.txn(submission.request.write(Term.rep))
              in .wrap?
                reply = Rack.txn(
                  submission.request.write(Term.rep),
                  submission.response.write(Term.rep(Term.of(:err, observation.detail))),
                )
              in .close?
                # Change the readout of this specific `client` node to close it. Others
                # aren't going to be affected.
                readout = Term.of(:dn, observation.detail)
              end
            end
          end

          txns << Rack.txn(
            Rack.txn(submission.client, {2, readout}),
            reply,
          )
        end
      end
    end

    def merge_policy : MergePolicy
      MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield @encoder.edge
      yield @decoder.edge

      case key = @transport.key
      in Term
      in EdgeKey then yield key.edge
      end
    end
  end

  # Represents a submission made by an `HttpClient` to its corresponding HTTP
  # client machine.
  module HttpSubmission
    alias Any = None | Some

    defrecord None, client : NodeRef(HttpClient)
    defrecord Some, client : NodeRef(HttpClient), request : Place::Occupied, response : Place::Empty
  end

  # |@ rack.client.transport
  #
  # |@summary
  # Transports supported by the client node.

  # |@ rack.client.transport.renew
  #
  # |@summary
  # The `renew` pair which all client transports accept.
  #
  # |@block
  # If `renew: true`, uses `(pending _string)` instead of `(dn _string)` when
  # a previously established connection breaks or closes.
  #
  # `renew: false` by default.
  #
  # Rack clients attempt to *connect* repeatedly, with backoff. However, they do
  # not attempt automatic *re*connects after (or in case) an *established* connection
  # breaks. You can enable reconnects in such cases by setting `renew: true`.
  #
  # We do not enable reconnects by default because doing so could create state sync bugs and
  # the like -- when the client reconnects faster than you can detect the connection was dropped,
  # a distant cousin of the ABA problem. It would be your problem, of course, not `client`'s --
  # it gives you exactly one frame where the `dn` is there, so you can detect it and suspend
  # everything quickly. But if you do not do that, we would rather give you a reliable way
  # to detect closure at your own pace and repair things, than consume `dn` silently and
  # leave you confused. A new connection is a new connection, after all, and we'd like
  # the boundary in between to be clearly recongizable.
  #
  # If your protocol or the way you use `client` allows you to, you may actually want
  # automatic reconnects. That's why `renew: true` exists, to relieve you of the need
  # to manually reset the client.
  #
  # You can still reconnect a broken client by clearing its status, either manually
  # (by literally deleting the status) or through rules.

  class SocketClient
    alias Transport = WsTransport | WssTransport | TcpTransport | UnixTransport

    defrecord WsTransport,
      host : String,
      port : UInt16,
      path : String,
      key : Key,
      link : Link,
      renew : Bool

    defrecord WssTransport,
      host : String,
      port : UInt16,
      path : String,
      key : Key,
      link : Link,
      renew : Bool

    defrecord TcpTransport,
      host : String,
      port : UInt16,
      key : Key,
      link : Link,
      renew : Bool

    defrecord UnixTransport,
      path : NormalPath,
      key : Key,
      link : Link,
      renew : Bool

    # Recognizes a socket transport *term*.
    def self.transport?(term : Term) : Transport?
      Term.case(term) do
        # |@ rack.client.transport
        #
        # |@pattern
        # (ws host_ port←(%number u16) (%optional path_string)
        #   ⍊ key_⋮ master
        #     link_⋮ stream
        #     renew⋮ false)
        #
        # |@key host rack.[network].host
        # |@key port
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        # |@key renew rack.client.transport.renew
        #
        # |@block
        # A plain WebSocket client at *host*:*port* on *path*.
        #
        # |@example
        # Here is how you can connect to a WebSocket server running at `127.0.0.1:5000`,
        # and send it the message `"Kaixo mundua"`.
        #
        # ```wwml
        # (cell @in "Kaixo mundua")
        # (cell @out)
        # (client (@in -> (ws local 5000) -> @out))
        # ```
        #
        # If the server is a simple echo server, the above will evolve as follows:
        #
        # ```wwml
        # ;; Frame 1 (assuming the client connected successfully)
        # ;; The message is travelling over the wire.
        #
        # (cell @in)
        # (cell @out)
        # (client (@in -> (ws local 5000) -> @out) up)
        #
        # ;; Frame 2
        # ;; The echo has arrived.
        #
        # (cell @in)
        # (cell @out "Kaixo mundua")
        # (client (@in -> (ws local 5000) -> @out) up)
        # ```
        matchpiT(<<-'WWML', path: String) do
        (ws hostQ_ port←(%number u16) (%optional "" path_string)
          ⍊ key: (%optional master keyQ_)
            link: (%optional stream linkQ_)
            renew⋮ false)
        WWML
          return unless host = Net.host?(hostQ)
          return unless link = Net.link?(linkQ)
          return unless key = Net.key?(keyQ)

          WsTransport.new(host, port, path, key, link, renew.true?)
        end

        # |@ rack.client.transport
        #
        # |@pattern
        # (wss host_ port←(%number u16) (%optional path_string)
        #   ⍊ key_⋮ master
        #     link_⋮ stream
        #     renew⋮ false)
        #
        # |@key host rack.[network].host
        # |@key port
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        # |@key renew rack.client.transport.renew
        #
        # |@block
        # A secure WebSocket client at *host*:*port* on *path*.
        matchpiT(<<-'WWML', path: String) do
        (wss hostQ_ port←(%number u16) (%optional "" path_string)
          ⍊ key: (%optional master keyQ_)
            link: (%optional stream linkQ_)
            renew⋮ false)
        WWML
          return unless host = Net.host?(hostQ)
          return unless link = Net.link?(linkQ)
          return unless key = Net.key?(keyQ)

          WssTransport.new(host, port, path, key, link, renew.true?)
        end

        # |@ rack.client.transport
        #
        # |@pattern
        # (tcp host_ port←(%number u16) ⍊ key_⋮ master link_⋮ stream renew⋮ false)
        #
        # |@key host rack.[network].host
        # |@key port
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        # |@key renew rack.client.transport.renew
        #
        # |@block
        # [NetStrings](https://cr.yp.to/proto/netstrings.txt) over TCP at *host*:*port*.
        #
        # |@example
        # ```wwml
        # (cell @in "Kaixo mundua")
        # (cell @out)
        # (client (@in -> (tcp local 5000) -> @out))
        # ```
        matchpiT(<<-'WWML') do
        (tcp hostQ_ port←(%number u16)
          ⍊ key: (%optional master keyQ_)
            link: (%optional stream linkQ_)
            renew⋮ false)
        WWML
          return unless host = Net.host?(hostQ)
          return unless link = Net.link?(linkQ)
          return unless key = Net.key?(keyQ)

          TcpTransport.new(host, port, key, link, renew.true?)
        end

        # |@ rack.client.transport
        #
        # |@pattern
        # (unix path_string ⍊ key_⋮ master link_⋮ stream renew⋮ false)
        #
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        # |@key renew rack.client.transport.renew
        #
        # |@block
        # [NetStrings](https://cr.yp.to/proto/netstrings.txt) over a Unix socket at *path*.
        #
        # |@example
        # ```wwml
        # (cell @in "Kaixo mundua")
        # (cell @out)
        # (client (@in -> (unix "/tmp/example.sock") -> @out))
        # ```
        matchpi(<<-'WWML', path: NormalPath) do
        (unix path_string
          ⍊ key: (%optional master keyQ_)
            link: (%optional stream linkQ_)
            renew⋮ false)
        WWML
          return unless link = Net.link?(linkQ)
          return unless key = Net.key?(keyQ)

          UnixTransport.new(path, key, link, renew.true?)
        end

        otherwise { }
      end
    end
  end

  class HttpClient
    alias Transport = HttpTransport | HttpsTransport

    defrecord HttpTransport,
      host : String,
      port : UInt16,
      key : Key

    defrecord HttpsTransport,
      host : String,
      port : UInt16,
      key : Key

    # Recognizes an HTTP transport *term*.
    def self.transport?(term : Term) : Transport?
      Term.case(term) do
        # |@ rack.client.transport
        #
        # |@pattern
        # (http host_ (%optional 8080 port_) ⍊ key_⋮ master)
        #
        # |@key host rack.[network].host
        # |@key port
        # |@key key rack.[network].key
        #
        # |@block
        # Connects to an HTTP server at *host*:*port*.
        #
        # HTTP requests use the HTTP request language (see `http.request`). HTTP responses
        # use the HTTP response language (see `http.response`).
        #
        # |@example
        # Sending a request to a local server:
        #
        # ```wwml
        # (cell @request (get "/"))
        # (cell @response)
        # (client (@request -> (http local 5000) -> @response))
        # ```
        #
        # Sending a request to a remote server:
        #
        # ```wwml
        # (cell @request (get "/"))
        # (cell @response)
        # (client (@request -> (http "example.org") -> @response))
        # ```
        #
        # Notice how you can omit the port `8080`.
        #
        # You can use `rack.queue` instead of `cell` to queue requests, responses,
        # or both:
        #
        # ```wwml
        # (queue (@request @requests)
        #   ((get "/")
        #    (get "/posts")
        #    (get "/employees")))
        #
        # (queue (@response @responses) ())
        #
        # ;; Take a request from the front of the requests queue -- `@request`.
        # ;; Put the resulting response at the back of the responses queue -- `@responses`.
        # (client (@request -> (http "example.org" 8080) -> @responses))
        # ```
        matchpiT %{(http hostQ_ (%optional 8080 port←(%number u16)) ⍊ key: (%optional master keyQ_))} do
          return unless host = Net.host?(hostQ)
          return unless key = Net.key?(keyQ)

          HttpTransport.new(host, port, key)
        end

        # |@ rack.client.transport
        #
        # |@pattern
        # (https host_ (%optional 443 port_) ⍊ key_⋮ master)
        #
        # |@key host rack.[network].host
        # |@key port
        # |@key key rack.[network].key
        #
        # |@block
        # Connects to an HTTPS server at *host*:*port*.
        matchpiT %{(https hostQ_ (%optional 443 port←(%number u16)) ⍊ key: (%optional master keyQ_))} do
          return unless host = Net.host?(hostQ)
          return unless key = Net.key?(keyQ)

          HttpsTransport.new(host, port, key)
        end

        otherwise { }
      end
    end
  end

  class Server
    alias Port = ExclusivePort | SharedPort | AutoPort

    defrecord ExclusivePort, port : UInt16
    defrecord SharedPort, port : UInt16
    defrecord AutoPort

    # Recognizes a server port *term*.
    def self.port?(term : Term) : Port?
      # |@ rack.server.port
      #
      # |@summary
      # Description of a server port.
      Term.case(term) do
        # |@ rack.server.port
        #
        # |@pattern
        # (%number u16)
        #
        # |@block
        # A constant port.
        #
        # |@example
        # ```wwml
        # 5000
        # ```
        matchpi %{(%number u16)} do
          ExclusivePort.new(term.to(UInt16))
        end

        # |@ rack.server.port
        #
        # |@pattern
        # (shared port←(%number u16))
        #
        # |@block
        # A shared constant port (`SO_REUSEPORT`).
        #
        # |@example
        # ```wwml
        # (shared 5000)
        # ```
        matchpiT %{(shared port←(%number u16))} do
          SharedPort.new(port)
        end

        # |@ rack.server.port
        #
        # |@pattern
        # auto
        #
        # |@block
        # Asks the operating system for an unused port. The assigned port can be
        # learned from the server's `up` status. The `up` status is different for
        # servers with an `auto` port, in that it also tells the port:
        # `(up port: (%number u16))`.
        matchpi %{auto} do
          AutoPort.new
        end

        otherwise { }
      end
    end

    alias Transport = HttpTransport | WsTransport | TcpTransport | UnixTransport

    defrecord HttpTransport, host : String, port : Port, key : Key
    defrecord WsTransport, host : String, port : Port, key : Key, link : Link
    defrecord TcpTransport, host : String, port : Port, key : Key, link : Link
    defrecord UnixTransport, path : NormalPath, key : Key, link : Link

    # Recognizes a server transport specification *term*.
    def self.transport?(term : Term) : Transport?
      # |@ rack.server.transport
      #
      # |@summary
      # Transports supported by the server node.

      Term.case(term) do
        # |@ rack.server.transport
        #
        # |@pattern
        # (tcp host_ port_ ⍊ key_⋮ master link_⋮ stream)
        #
        # |@key host rack.[network].host
        # |@key port rack.[network].port
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        #
        # |@block
        # [NetStrings](https://cr.yp.to/proto/netstrings.txt) over TCP at *host*:*port*.
        #
        # |@example
        # Here is how you can create a simple TCP echo server.
        #
        # ```wwml
        # (server (@pool (tcp local 5000))
        #   (feed (@in front) (@out back)))
        # (circuit @pool)
        # ```
        matchpiT %{(tcp hostQ_ portQ_ ⍊ key: (%optional master keyQ_) link: (%optional stream linkQ_))} do
          return unless host = Net.host?(hostQ)
          return unless port = port?(portQ)
          return unless key = Net.key?(keyQ)
          return unless link = Net.link?(linkQ)

          TcpTransport.new(host, port, key, link)
        end

        # |@ rack.server.transport
        #
        # |@pattern
        # (unix path_string ⍊ key_⋮ master link_⋮ stream)
        #
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        #
        # |@block
        # [NetStrings](https://cr.yp.to/proto/netstrings.txt) over a Unix socket at *path*.
        #
        # |@example
        # Here is how you can create a simple UNIX echo server. Please note that
        # the file at *path* must not exist. Otherwise, the server will refuse
        # to start until *path* is absent -- at which point it will start just fine.
        #
        # ```wwml
        # (server (@pool (unix "/tmp/example.sock"))
        #   (feed (@in front) (@out back)))
        # (circuit @pool)
        # ```
        matchpiT %{(unix path_string ⍊ key: (%optional master keyQ_) link: (%optional stream linkQ_))}, path: NormalPath do
          return unless key = Net.key?(keyQ)
          return unless link = Net.link?(linkQ)

          UnixTransport.new(path, key, link)
        end

        # |@ rack.server.transport
        #
        # |@pattern
        # (http host_ port_ ⍊ key_⋮ master)
        #
        # |@key host rack.[network].host
        # |@key port rack.[network].port
        # |@key key rack.[network].key
        #
        # |@block
        # An HTTP server at *host*:*port*.
        #
        # HTTP requests use the HTTP request language (see `http.request`).
        # HTTP responses use the HTTP response language (see `http.response`).
        #
        # |@example
        # Here's a simple HTTP server that displays `Hello World` on the home page,
        # and `Not found` on all other pages. It'll refuse all other requests with
        # status code 400.
        #
        #
        # ```wwml
        # (server (@pool (http local 5000))
        #   (backsys
        #     {¦ -response_}
        #       <> {response: (bad-request)}
        #     {¦ request: [get _] -response_}
        #       <> {response: (not-found ⟬‸<h1 style="color: red">Not found</h1>‸⟭)}
        #     {¦ request: [get ["/"]] -response_}
        #       <> {response: (ok ⟬‸<h1>Hello World</h1>‸ ⁑ text/html⟭)}))
        #
        # (circuit @pool)
        # ```
        #
        # If we send an unsupported request:
        #
        # ```wwml
        # (cell @in (post "/" "hi"))
        # (cell @out)
        # (client (@in -> (http local 5000) -> @out))
        # ```
        #
        # We get the correct response:
        #
        # ```wwml
        # (cell @in)
        # (cell @out (bad-request))
        # (client (@in -> (http local 5000) -> @out) up)
        # ```
        matchpiT %{(http hostQ_ portQ_ ⍊ key: (%optional master keyQ_))} do
          return unless host = Net.host?(hostQ)
          return unless port = Server.port?(portQ)
          return unless key = Net.key?(keyQ)

          HttpTransport.new(host, port, key)
        end

        # |@ rack.server.transport
        #
        # |@pattern
        # (ws host_ port_ ⍊ key_⋮ master link_⋮ stream)
        #
        # |@key host rack.[network].host
        # |@key port rack.[network].port
        # |@key key rack.[network].key
        # |@key link rack.[network].link
        #
        # |@block
        # A plain WebSocket server at *host*:*port*. If there is an existing HTTP server
        # at *port* (within the same circuit!), extends it with WebSocket support.
        #
        # |@example
        # Here's how you can create a simple WebSocket echo server.
        #
        # ```wwml
        # (server (@pool (ws local 5000))
        #   (feed (@in front) (@out back)))
        # (circuit @pool)
        # ```
        matchpiT %{(ws hostQ_ portQ_ ⍊ key: (%optional master keyQ_) link: (%optional stream linkQ_))} do
          return unless host = Net.host?(hostQ)
          return unless port = Server.port?(portQ)
          return unless key = Net.key?(keyQ)
          return unless link = Net.link?(linkQ)

          WsTransport.new(host, port, key, link)
        end

        otherwise { }
      end
    end

    defrecord ServerSpec,
      decoder : Format::Decoder,
      transport : Transport,
      encoder : Format::Encoder

    def self.spec?(term : Term) : ServerSpec?
      # |@ rack.server.spec
      #
      # |@summary
      # Specification of a server.
      Term.case(term) do
        # |@ rack.server.spec
        #
        # |@pattern
        # (decoder_ -> transport_ -> encoder_)
        #
        # |@key decoder rack.[network].decoder
        # The decoder that all client devices will use to parse ingoing bytes
        # into terms.
        #
        # |@key transport rack.[network].transport
        # The transport to use.
        #
        # |@key encoder rack.[network].encoder
        # The encoder that all client devices will use to convert terms to
        # outgoing bytes.
        #
        # |@block
        # The full form of the spec.
        #
        # ### Socket servers
        #
        # For socket servers, the full form of the *encoder* `(_ @_)`, *decoder*, or both
        # can be extended with the `capacity` pair: `capacity: (%number u32)`.
        #
        # `capacity` caps the number of messages in the ingoing queue, the outgoing queue,
        # or both. If a capped queue contains *capacity* or more messages, the client
        # device will refuse to accept new messages.
        #
        # `capacity` only works with transports whose `link` implements backpressure
        # (such as `link: handoff`; see `rack.[network].link`).
        #
        # |@example
        # ```wwml
        # (server (@pool ((text @request) -> (http local 5000) -> (text @response)))
        #   (cell @response (ok "Hello World")))
        # (circuit @pool)
        # ```
        #
        # Limiting the capacity of the ingoing message queue means the client device will
        # refuse to accept more messages until the ingoing message queue is exhausted:
        #
        # ```wwml
        # ;; Frame 0 (seed)
        #
        # (server (@pool ((text @in capacity: 1) -> (ws local 5000 link: handoff) -> (text @out)))
        #   (feed (@in front) (@out back)))
        # (circuit @pool)
        #
        # (queue (@name @names) ("Alice" "Bob" "Charlie"))
        # (client (@name -> (ws local 5000 link: handoff) -> @replies))
        # ```
        #
        # The client above is broken: it doesn't have anywhere to put replies. Thanks to
        # the combination of `link: handoff` and `capacity: 1`, the client will only send
        # `"Alice"` to the client device; which is promptly moved into the outgoing queue,
        # and stalls there since it has nowhere to go. To illustrate:
        #
        # ```wwml
        # ;; Frame N (omitting server)
        #
        # (circuit @pool
        #   (device
        #     (cell @id "unique client device id")
        #     (cell @in ())
        #     (cell @out ())
        #     (feed (@in front) (@out back))))
        #
        # (queue (@name @names) ("Alice" "Bob" "Charlie"))
        # (client (@name -> (ws local 5000 link: handoff) -> @replies)
        #   up)
        #
        # ;; Frame N+1
        #
        # (circuit @pool
        #   (device
        #     (cell @id "unique client device id")
        #     (cell @in ("Alice"))
        #     (cell @out ())
        #     (feed (@in front) (@out back))))
        #
        # (queue (@name @names) ("Bob" "Charlie"))
        # (client (@name -> (ws local 5000 link: handoff) -> @replies)
        #   up)
        #
        # ;; Frame N+2
        #
        # (circuit @pool
        #   (device
        #     (cell @id "unique client device id")
        #     (cell @in ())
        #     (cell @out ("Alice"))
        #     (feed (@in front) (@out back))))
        #
        # (queue (@name @names) ("Bob" "Charlie"))
        # (client (@name -> (ws local 5000 link: handoff) -> @replies)
        #   up)
        # ```
        #
        # `"Alice"` will sit in the client device's out queue until the connection is
        # dropped or until `client` finally fixes itself and adds a replies cell or queue:
        #
        # ```wwml
        # ;; Frame N+M
        #
        # (circuit @pool
        #   (device
        #     (cell @id "unique client device id")
        #     (cell @in ())
        #     (cell @out ("Alice"))
        #     (feed (@in front) (@out back))))
        #
        # (queue (@name @names) ("Bob" "Charlie"))
        # (queue (@reply @replies) ())
        # (client (@name -> (ws local 5000 link: handoff) -> @replies)
        #   up)
        #
        # ;; Frame N+M+1
        #
        # (circuit @pool
        #   (device
        #     (cell @id "unique client device id")
        #     (cell @in ())
        #     (cell @out ())
        #     (feed (@in front) (@out back))))
        #
        # (queue (@name @names) ("Bob" "Charlie"))
        # (queue (@reply @replies) ("Alice"))
        # (client (@name -> (ws local 5000 link: handoff) -> @replies)
        #   up)
        # ```
        #
        # After this, *names* proceed to be sent properly.
        #
        # You can similarly limit the out queue:
        #
        # ```wwml
        # (server (@pool ((text @in capacity: 1) -> (ws local 5000 link: handoff) -> (text @out capacity: 1)))
        #   (feed (@in front) (@back out)))
        # (circuit @pool)
        # ```
        #
        # In the above, I limited *both* of them. This means only one message gets to enter
        # the client device's in queue. Then if it is moved away for processing, more messages
        # can enter the client device. When a reply is put in the client device's out queue,
        # no more messages are accepted until the other side confirms it received it.
        matchpi %{(decoderQ_dict -> transportQ_ -> encoderQ_dict)} do
          return unless decoder = Format.decoder?(decoderQ)
          return unless transport = transport?(transportQ)
          return unless encoder = Format.encoder?(encoderQ)

          ServerSpec.new(decoder, transport, encoder)
        end

        # |@ rack.server.spec
        #
        # |@pattern
        # transport_
        #
        # |@key transport rack.[network].transport
        # The transport to use.
        #
        # |@block
        # The short form of the spec. It is a shorthand for `(text @in) -> <your transport> -> (text @out)`.
        #
        # |@example
        # ```wwml
        # (server (@pool (ws local 5000))
        #   (feed (@in front) (@out back)))
        # (circuit @pool)
        # ```
        otherwise do
          return unless transport = transport?(term)

          decoder = Format::Decoder.new(Term.of(:edge, :in), Format::Plaintext.new)
          encoder = Format::Encoder.new(Term.of(:edge, :out), Format::Plaintext.new)
          ServerSpec.new(decoder, transport, encoder)
        end
      end
    end
  end
end

# format

# Implementations of formats supported by Rack network encoders and decoders.
module ::Ww::Rack::Net::Format
  extend self

  class EncodeError < Exception
  end

  class DecodeError < Exception
  end

  alias Any = Binary | Plaintext | RawJSON | TermJSON | TermML | TermPrettyML

  def recognize?(term : Term) : Any?
    # |@ rack.[network].format
    #
    # |@summary
    # Description of how to (de)serialize terms.
    Term.case(term) do
      # |@ rack.[network].format
      #
      # |@pattern
      # binary
      #
      # |@block
      # Arbitrary binary payloads (blob terms), e.g. `⟬de ad be ef⟭`.
      #
      # It is possible to *send* (but not receive) strings with `format: binary`. In
      # that case, the string's UTF-8 byte representation is sent. If you want to send
      # *and* receive strings, consider using `text`.
      #
      # NOTE: For transports that do not support content-type (TCP, UNIX, WebSockets etc.),
      # the blob's media type will be stripped before the blob is sent.
      matchpi %{binary} do
        Binary.new
      end

      # |@ rack.[network].format
      #
      # |@pattern
      # text
      #
      # |@block
      # Send and receive string terms, transmitted over the wire as UTF-8.
      # E.g. `"hello world"`.
      matchpi %{text} do
        Plaintext.new
      end

      # |@ rack.[network].format
      #
      # |@pattern
      # json
      #
      # |@block
      # (De)serializes terms into raw JSON. Note that not all term map to JSON exactly.
      # So some serialization is only one-way.
      #
      # For example, the term `(+ 1 2 x: 100 y: 200)` is serialized by `format: json`
      # to `{"0": "+", "1": 1, "2": 2, "x": 100, "y": 200}`, which in turn deserializes
      # to the term `{"0": "+", "1": 1, "2": 2, "x": 100, "y": 200}`.
      #
      # So use `format: json `only as a last resort or in highly controlled circumstances.
      # As an example of the latter, consider the term `{"x": 100, "y": 200}`. It (de)serializes
      # nicely. If you can restrict yourself to using such kinds of well-serializable terms at
      # the boundaries of your programs, feel free to use raw `format: json`. Otherwise,
      # prefer `format: termjson`, in which we serialize terms into JSON objects properly
      # tagged with types etc.
      matchpi %{json} do
        RawJSON.new
      end

      # |@ rack.[network].format
      #
      # |@pattern
      # termjson
      #
      # |@block
      # (De)serializes terms into S-expression-like JSON. Basically, represents terms
      # with an "AST" of sorts.
      matchpi %{termjson} do
        TermJSON.new(indent: 0u32)
      end

      # |@ rack.[network].format
      #
      # |@pattern
      # (termjson
      #   ⍊ indent_: (%optional 0 (%number 0 <= (whole _) <= 16))
      #     max-nesting_: (%optional 64 (%number u32)))
      #
      # |@key indent
      # Specifies the indentation to use. `0` disables all whitespace, not
      # just indentation.
      #
      # |@key max-nesting
      # Specifies the maximum allowed nesting. Deeper objects cause an encode
      # or decode error.
      matchpi(<<-'WWML') do
        (termjson
          ⍊ indent_: (%optional 0 (%number 0 <= (whole _) <= 16))
            max-nesting_: (%optional 64 (%number u32)))
        WWML
        TermJSON.new(
          indent: indent.to(UInt32),
          max_nesting: max_nesting.to(UInt32),
        )
      end

      # |@ rack.[network].format
      #
      # |@pattern
      # ml
      #
      # |@block
      # Uses a compact, restricted subset of WwML to (de)serialize terms
      # transparently for you.
      #
      # Compact ML includes the following parts of the WwML grammar:
      # - Number literals such as `100`, `1.23`, `≈100`, `1/2`.
      # - String literals such as `"hello"`.
      # - Symbol literals such as `xyz`, `⸍qux⸝`.
      # - Boolean literals `true` and `false`.
      # - Dictionary terms of the general form:  `()`, `(+ 1 2)`, `(+ 1 2 x: 100 y: 200)`,
      #   etc. Even pairsonly dictionaries are represented this way: `(x: 100 y: 200)`.
      #
      # NOTE: Right now, this still uses the full-blown WwML parser; which means
      # `ml` is vulnerable to all sorts of things; in the future, we plan to use
      # a smaller, faster, better fortified parser for this, since we expect `format: ml`
      # to be Internet-facing in some scenarios.
      matchpi %{ml} do
        TermML.new
      end

      # |@ rack.[network].format
      #
      # |@pattern
      # prettyml
      #
      # |@block
      # Uses WwML to encode (pretty print) the term, with all the shorthands and
      # associated slowness. May produce multiline output. For example, `±x`
      # is serialized as `(%let x _number)` when using `ml`, but with `prettyml`,
      # it is serialized as `±x`.
      #
      # Use this for debugging / visualization only. `prettyml` is not guaranteed
      # to be fast -- not to parse, nor to pretty print.
      matchpi %{prettyml} do
        TermPrettyML.new
      end

      otherwise { }
    end
  end
end

# format/termjson

module ::Ww::Rack::Net::Format
  # Implementation of the TermJSON format.
  struct TermJSON
    # Setting *indent* to `0` disables all whitespace, not just indents.
    def initialize(
      @indent : UInt32 = 4u32,
      @max_nesting : UInt32 = 64u32,
    )
    end

    # Encodes *term* using the TermJSON format, writes it to *io*.
    def encode(io : IO, term : Term) : Nil
      JSON.build(io, indent: @indent.zero? ? nil : @indent) do |json|
        json.max_nesting = @max_nesting.to_i
        encode(json, term)
      end
    rescue e : JSON::Error
      raise EncodeError.new(e.message || "termjson encode error")
    end

    # Decodes a TermJSON term representation arriving on *io*.
    def decode(io : IO) : Term
      parser = JSON::PullParser.new(io)
      parser.max_nesting = @max_nesting.to_i
      decode(parser)
    rescue e : JSON::ParseException
      raise DecodeError.new(e.message || "termjson decode error")
    end

    private def encode(json : JSON::Builder, term : Term) : Nil
      encode(json, Term[term])
    end

    private def encode(json : JSON::Builder, term : Term::Num) : Nil
      case repr = term.repr
      in Int64
        json.array do
          json.string("int64")
          json.number(repr)
        end
      in Float32
        json.array do
          json.string("float32")
          json.number(repr)
        end
      in BigRational
        json.array do
          json.string("rational")
          json.string(repr.numerator)
          json.string(repr.denominator)
        end
      end
    end

    private def encode(json : JSON::Builder, term : Term::Str) : Nil
      json.array do
        json.string("string")
        json.string(term.to(String))
      end
    end

    private def encode(json : JSON::Builder, term : Term::Sym) : Nil
      json.array do
        json.string("symbol")
        json.string(term.to(String))
      end
    end

    private def encode(json : JSON::Builder, term : Term::Boolean) : Nil
      json.array do
        json.string("boolean")
        json.bool(term.true?)
      end
    end

    private def encode(json : JSON::Builder, term : Term::Dict) : Nil
      json.array do
        json.string("dict")

        json.array do
          term.items.each do |item|
            encode(json, item)
          end
        end

        next if term.itemsonly?

        json.array do
          term.pairspart.each_entry(in: Term::Dict.entries_ord) do |key, value|
            json.array do
              encode(json, key)
              encode(json, value)
            end
          end
        end
      end
    end

    private def encode(json : JSON::Builder, term : Term::Blob) : Nil
      json.array do
        json.string("blob")
        if classif = term.classif?
          json.string(classif)
        else
          json.null
        end
        json.string { |sink| Base64.strict_encode(term, sink) }
      end
    end

    private def decode(parser : JSON::PullParser) : Term
      parser.read_begin_array

      type = parser.read_string

      case type
      when "symbol"
        # ["symbol", value_string]
        id = parser.read?(String) || parser.raise("expected a string")
        result = Term.of(Term::Sym.new(id))
      when "int64"
        # ["int64", value_number]
        result = Term.of(parser.read?(Int64) || parser.raise("expected a number"))
      when "float32"
        # ["float32", value_number]
        result = Term.of(parser.read?(Float32) || parser.raise("expected a number"))
      when "rational"
        # ["rational", numerator_string, denominator_string]
        numQ = parser.read?(String) || parser.raise("expected a string numerator")
        denQ = parser.read?(String) || parser.raise("expected a string denominator")
        begin
          num = BigInt.new(numQ, base: 10)
          den = BigInt.new(denQ, base: 10)
        rescue ArgumentError
          parser.raise("malformed numerator or denominator")
        end

        result = Term.of(BigRational.new(num, den))
      when "string"
        # ["string", value_string]
        result = Term.of(parser.read?(String) || parser.raise("expected a string"))
      when "boolean"
        # ["boolean", value_boolean]
        result = Term.of(parser.read?(Bool) || parser.raise("expected a boolean"))
      when "dict"
        # ["dict", [...items]]
        # ["dict", [...items], [...pairs]]
        dict = Term::Dict.build do |commit|
          # ["dict", ⏏[...items]⏏ ···
          parser.read_array do
            commit << decode(parser)
          end

          # ["dict", [...items]]
          next if parser.kind.end_array?

          # ["dict", [...items], ⏏[...pairs]⏏]
          parser.read_array do
            # [key, value]
            parser.read_begin_array
            key = decode(parser)
            value = decode(parser)
            parser.read_end_array

            commit.with(key, value)
          end
        end

        result = Term.of(dict)
      when "blob"
        # ["blob", mime_string, value_string]
        # value is base64-encoded binary payload

        if mime = parser.read_string_or_null
          begin
            media_type = MIME::MediaType.parse(mime)
          rescue e : MIME::Error
            parser.raise("invalid MIME type: #{e.message}")
          end

          classif = Term::Blob::Classif.of(media_type)
        end

        value = parser.read_string

        # TODO: Sadly there's no way I'm aware of to stream the string into
        # Base64.decode() and then into blob() right away. We have to do
        # the intermediate allocation of *value* because JSON::PullParser
        # is eager...
        blob = Term::Blob.build(classif: classif) do |io|
          Base64.decode(value, io)
        end

        result = Term.of(blob)
      else
        parser.raise("unrecognized term type `#{type}`")
      end

      parser.read_end_array

      result
    end
  end
end

# format/rawjson

module ::Ww::Rack::Net::Format
  # Implementation of the RawJSON format.
  struct RawJSON
    # Encodes *term* using the RawJSON format, writes it to *io*.
    def encode(io : IO, term : Term) : Nil
      JSON.build(io) do |json|
        encode(json, term)
      end
    rescue e : JSON::Error
      raise EncodeError.new(e.message || "rawjson encode error")
    end

    # Decodes a RawJSON term representation arriving on *io*.
    def decode(io : IO) : Term
      parser = JSON::PullParser.new(io)
      decode?(parser) || raise DecodeError.new("no representation for toplevel `null`")
    rescue e : JSON::ParseException
      raise DecodeError.new(e.message || "rawjson decode error")
    end

    private def encode(json : JSON::Builder, term : Term) : Nil
      encode(json, Term[term])
    end

    private def encode(json : JSON::Builder, term : Term::Num) : Nil
      case repr = term.repr
      in Int64, Float32
        json.number(repr)
      in BigRational
        json.number(repr.to_f64)
      end
    end

    private def encode(json : JSON::Builder, term : Term::Str | Term::Sym) : Nil
      json.string(term.to(String))
    end

    private def encode(json : JSON::Builder, term : Term::Boolean) : Nil
      json.bool(term.true?)
    end

    private def encode(json : JSON::Builder, term : Term::Dict) : Nil
      if term.itemsonly?
        json.array do
          term.items.each do |item|
            encode(json, item)
          end
        end
        return
      end

      json.object do
        # Generic dictionary.
        term.each_entry(in: Term::Dict.entries_ord) do |key, value|
          if key.type.string?
            json.string(key.to(String))
          else
            # x: 100 becomes "x": 100
            # {x: 100, y: 200}: 300 becomes "{x: 100, y: 200}": 300
            #
            # When we decode, we can only recover the key if the user explicitly tells
            # us to (e.g. through a schema).
            json.string(ML.compact(key))
          end

          encode(json, value)
        end
      end
    end

    private def encode(json : JSON::Builder, term : Term::Blob) : Nil
      json.string do |io|
        Base64.strict_encode(term, io)
      end
    end

    private def decode?(parser : ::JSON::PullParser) : Term?
      case parser.kind
      in .null?
        parser.read_null
      in .bool?
        Term.of(parser.read_bool)
      in .int?
        Term.of(parser.read_int)
      in .float?
        Term.of(parser.read_float)
      in .string?
        Term.of(parser.read_string)
      in .begin_array?
        result = Term::Dict.build do |commit|
          parser.read_array do
            commit << decode?(parser)
          end
        end

        Term.of(result)
      in .begin_object?
        result = Term::Dict.build do |commit|
          parser.read_object do |key, _|
            commit.with(Term.of(key), decode?(parser))
          end
        end

        Term.of(result)
      in .end_array?, .end_object?, .eof?
        parser.raise("unexpected input")
      end
    end
  end
end

# format/binary

module ::Ww::Rack::Net::Format
  # Implementation of the Binary format.
  struct Binary
    # Encodes *term* using the Binary format, writes it to *io*.
    def encode(io : IO, term : Term) : Nil
      unless payload = term.as_blob? || term.as_s?
        raise EncodeError.new("encoder: `binary` format expects a blob or string payload")
      end

      io.write(payload.to_slice) # Raw bytes or UTF-8 bytes.
    end

    # Decodes a Binary term representation arriving on *io*.
    def decode(io src : IO) : Term
      Term.of(Term::Blob.build { |dst| IO.copy(src, dst) })
    end
  end
end

# format/plaintext

module ::Ww::Rack::Net::Format
  # Implementation of the Plaintext format.
  struct Plaintext
    # Encodes *term* using the Plaintext format, writes it to *io*.
    def encode(io : IO, term : Term) : Nil
      unless payload = term.as_s?
        raise EncodeError.new("encoder: `plaintext` format expects a string payload")
      end

      io.write(payload.to_slice) # UTF-8 bytes.
    end

    # Decodes a Plaintext term representation arriving on *io*.
    def decode(io : IO) : Term
      string = io.gets_to_end
      Term.of(string.scrub)
    end
  end
end

# format/ml

module ::Ww::Rack::Net::Format
  # Implementation of the TermML format.
  struct TermML
    # Encodes *term* using the TermML format, writes it to *io*.
    def encode(io : IO, term : Term) : Nil
      ML.compact(io, term)
    end

    # Decodes a TermML term representation arriving on *io*.
    def decode(io : IO) : Term
      string = io.gets_to_end

      begin
        # TODO: Use a simplified parser / subset of ML.
        #
        # NOTE: ML checks whether it's UTF-8 itself. We don't have to do
        # that here.
        ML.term(string)
      rescue e : ML::SyntaxError
        raise DecodeError.new(e.message)
      end
    end
  end
end

# format/prettyml

module ::Ww::Rack::Net::Format
  # Implementation of the PrettyML format.
  struct TermPrettyML
    # Encodes *term* using the PrettyML format, writes it to *io*.
    def encode(io : IO, term : Term) : Nil
      ML.display(io, term, maxwidth: 80)
    end

    # Decodes a PrettyML term representation arriving on *io*.
    def decode(io : IO) : Term
      string = io.gets_to_end

      begin
        # NOTE: ML checks whether it's UTF-8 itself. We don't have to do
        # that here.
        ML.term(string)
      rescue e : ML::SyntaxError
        raise DecodeError.new(e.message)
      end
    end
  end
end

# format/policy

module ::Ww::Rack::Net::Format
  enum Policy
    Clog
    Discard
    Wrap
    Close
  end

  # Recognizes a policy *term*.
  def self.policy?(term : Term) : Policy?
    # |@ rack.[network].policy
    #
    # |@summary
    # The ways in which to manifest format encoding/decoding failure.
    Term.case(term) do
      # |@ rack.[network].policy
      #
      # |@pattern
      # clog
      #
      # |@block
      # Messages that were encoded (and whose responses were decoded) successfully
      # proceed to the remote endpoint. Messages that failed to encode (or whose responses
      # failed to decode) stay in place, denying upstream progress.
      matchpi %{clog} do
        Policy::Clog
      end

      # |@ rack.[network].policy
      #
      # |@pattern
      # discard
      #
      # |@block
      # Messages that were encoded or decoded successfully proceed to the remote
      # endpoint. Messages that were not are dropped.
      matchpi %{discard} do
        Policy::Discard
      end

      # |@ rack.[network].policy
      #
      # |@pattern
      # wrap
      #
      # |@block
      # Messages are wrapped in a result type: `(ok msg_)` if decoded successfully,
      # where *msg* is the decoded message; or `(err detail_string)`, where *detail*
      # should explain why decoding failed.
      matchpi %{wrap} do
        Policy::Wrap
      end

      # |@ rack.[network].policy
      #
      # |@pattern
      # close
      #
      # |@block
      # Closes the connection if decoding fails.
      matchpi %{close} do
        Policy::Close
      end

      otherwise { }
    end
  end
end

# format/encoder

module ::Ww::Rack::Net::Format
  defrecord Encoder, edge : Term, format : Any

  # Recognizes an encoder specification *term*.
  def encoder?(term : Term) : Encoder?
    # |@ rack.[network].encoder
    #
    # |@summary
    # Description of an encoder.
    #
    # |@block
    # An encoder uses a *format* to convert a Wirewright term to an arbitrary byte
    # payload (blob).
    Term.case(term) do
      # |@ rack.[network].encoder
      #
      # |@pattern
      # @edge_
      #
      # |@block
      # Shorthand for `(@edge_ text)`. E.g., instead of writing `(@x text)`, you
      # can simply write `@x`.
      matchpi %{@_} do
        format = Plaintext.new
        Encoder.new(term, format)
      end

      # |@ rack.[network].encoder
      #
      # |@pattern
      # (format_ @edge_)
      #
      # |@key format rack.[network].format
      # The format to use. E.g., `ml`, `text`.
      #
      # |@block
      # Constructs an *encoder* for the given format.
      matchpi %{(formatQ_ @edge_)} do
        return unless format = Format.recognize?(formatQ)

        Encoder.new(edge, format)
      end

      otherwise { }
    end
  end
end

# format/decoder

module ::Ww::Rack::Net::Format
  defrecord Decoder, edge : Term, format : Any

  # Recognizes a decoder specification *term*.
  def decoder?(term : Term) : Decoder?
    # |@ rack.[network].decoder
    #
    # |@summary
    # Description of a decoder.
    #
    # |@block
    # A decoder uses a *format* to convert an arbitrary byte payload (blob) to
    # a Wirewright term.
    Term.case(term) do
      # |@ rack.[network].decoder
      #
      # |@pattern
      # @edge_
      #
      # |@block
      # Shorthand for `(@edge_ text)`. E.g., instead of writing `(@x text)`, you
      # can simply write `@x`.
      matchpi %{@_} do
        format = Plaintext.new
        Decoder.new(term, format)
      end

      # |@ rack.[network].decoder
      #
      # |@pattern
      # (format_ @edge_)
      #
      # |@key format rack.[network].format
      # The format to use. E.g., `ml`, `text`.
      #
      # |@block
      # Constructs a *decoder* for the desired format.
      matchpi %{(formatQ_ @edge_)} do
        return unless format = Format.recognize?(formatQ)

        Decoder.new(edge, format)
      end

      otherwise { }
    end
  end
end

class ::Ww::Rack::Worldboard
  struct Cooldown
    MIN_DURATION = 300.milliseconds
    MAX_DURATION = 30.seconds

    getter attempt : UInt32
    getter deadline : Time::Instant

    # :nodoc:
    def initialize(@attempt, @deadline)
    end

    def self.new(attempt : UInt32, rng : Random) : Cooldown
      exp = Math.min(MIN_DURATION * 2**attempt, MAX_DURATION)
      now = Time.instant
      delay = exp * (0.5..1.0).sample(rng) # Jitter
      new(attempt + 1, now + delay)
    end

    def finished? : Bool
      now = Time.instant
      @deadline < now
    end
  end
end

# worldboard/stream_client_machine

# worldboard/handoff_client_machine

# worldboard/http_client_machine

class ::Ww::Rack::Worldboard
  defrecord HttpConn, host : String, port : UInt32
  defrecord HttpsConn, host : String, port : UInt32

  defrecord HttpSpec,
    conn : HttpConn | HttpsConn,
    key : Term,
    ifmt : Net::Format::Any,
    ofmt : Net::Format::Any

  class HttpClientMachine
    include Entity

    Log = ::Log.for(self)

    alias ControlQueue = BlockingQueue(OutboundRequestSet | DismissMessage)

    defrecord OutboundRequestSet, requests : Set(Term)

    alias State = Connecting | Cooldown | Up | Dn | Busy

    defrecord Connecting, attempt : UInt32
    defrecord Up, attempt : UInt32
    defrecord Busy, attempt : UInt32
    defrecord Dn, detail : String

    getter id : EntityId
    getter spec : HttpSpec

    @state : State

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @spec, attempt : UInt32)
      @rng = Random::PCG32.new # for backoff jitter
      @state = Connecting.new(attempt)
      @rejected_requests = Set(Term).new
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, spec : HttpSpec, observations : AtomicQueue) : Nil
      Log.trace { "#{id}: connect" }

      begin
        case conn = spec.conn
        in HttpConn
          client = HTTP::Client.new(conn.host, conn.port.to_i, tls: nil)
        in HttpsConn
          tls_context = OpenSSL::SSL::Context::Client.new
          client = HTTP::Client.new(conn.host, conn.port.to_i, tls: tls_context)
        end
        client.connect_timeout = 30.seconds

        observations << ClientUp.new(id)

        Log.debug { "#{id}: up" }

        loop do
          msg = control.shift
          Log.trace { "#{id}: #{msg}" }

          case msg
          in OutboundRequestSet
            # TODO: execute requests from the set in parallel.
            msg.requests.each do |original_requestQ|
              requestQ = original_requestQ

              Term.case(requestQ) do
                # Encode request body with the encoder provided in the spec.
                matchpi %{[_symbol _ body_]} do
                  blob = Term::Blob.build do |io|
                    spec.ifmt.encode(io, body)
                  end

                  requestQ = Term.morph(requestQ, {2, blob})
                end

                otherwise { }
              end

              unless request = HttpRequestLanguage.decode?(requestQ, HTTP::Request)
                observations << ClientRequestRejected.new(id, original_requestQ, "malformed request")
                next
              end

              client.exec(request) do |response|
                responseQ = HttpResponseLanguage.encode(response)

                # Decode the response body using the decoder provided in the spec.
                Term.case(responseQ) do
                  matchpiT %{[_ [attachment bodyQ_blob]]} do
                    bodyQ.read do |io|
                      body = spec.ofmt.decode(io)
                      responseQ = Term.morph(responseQ, {1, 1, body})
                    end
                  end

                  matchpiT %{[_ [file _string bodyQ_blob]]} do
                    bodyQ.read do |io|
                      body = spec.ofmt.decode(io)
                      responseQ = Term.morph(responseQ, {1, 2, body})
                    end
                  end

                  matchpiT %{[_ bodyQ_blob]} do
                    bodyQ.read do |io|
                      body = spec.ofmt.decode(io)
                      responseQ = Term.morph(responseQ, {1, body})
                    end
                  end

                  otherwise { }
                end

                observations << ClientRequestCompleted.new(id, original_requestQ, responseQ)
              end
            rescue e : Net::Format::EncodeError
              observations << ClientRequestRejected.new(id, original_requestQ, e.message || "request encode error")
            rescue e : Net::Format::DecodeError
              observations << ClientRequestRejected.new(id, original_requestQ, e.message || "response decode error")
            end

            # Signal that we're ready for the next batch of requests.
            observations << ClientReady.new(id)
          in DismissMessage
            break
          end
        end
      rescue IO::Error | OpenSSL::Error
      end

      Log.trace { "#{id}: crashed or closed, unavailable" }
      observations << ClientUnavailable.new(id)
    rescue e : Exception
      Log.error(exception: e) { "#{id}: uncaught exception" }
      observations << ClientDn.new(id, e.message || "connection closed due to an implementation error")
    end

    def self.spawn(observations : AtomicQueue(Observation), spec : HttpSpec, attempt : UInt32 = 0u32) : HttpClientMachine
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) HttpClientMachine") do
        msgloop(id, control, spec, observations)
      end

      new(id, control, dismissal, spec, attempt)
    end

    def readout : Term
      case state = @state
      in Connecting, Cooldown
        Term.of(:connecting)
      in Up
        Term.of(:up)
      in Dn
        Term.of(:dn, state.detail)
      in Busy
        Term.of(:busy)
      end
    end

    def pending? : Bool
      # HTTP is request-response, so if there's no request, we're not going to
      # hold the circuit.
      !@state.is_a?(Up)
    end

    def deadline? : Time::Instant?
      @state.as?(Cooldown).try(&.deadline)
    end

    def turnover(observations : AtomicQueue) : Entity
      return self unless cooldown = @state.as?(Cooldown)
      return self unless cooldown.finished?

      # Respawn to make another attempt at connecting to the server.
      HttpClientMachine.spawn(observations, @spec, cooldown.attempt + 1)
    end

    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def rewrite(observation : ClientUp) : Entity?
      return self unless @id == observation.id

      if state = @state.as?(Connecting)
        @state = Up.new(state.attempt)
      else
        @state = Up.new(0u32)
      end

      self
    end

    def rewrite(observation : ClientDn) : Entity?
      return self unless @id == observation.id

      @state = Dn.new(observation.detail)
      self
    end

    def rewrite(observation : ClientUnavailable) : Entity?
      return self unless @id == observation.id

      case state = @state
      in Connecting, Up, Busy
        @state = Cooldown.new(state.attempt, @rng)
      in Dn, Cooldown
      end

      self
    end

    def rewrite(observation : ClientReady) : Entity?
      return self unless @id == observation.id

      # Reset the attempts counter only after the first successful request
      # batch. Crystal's HTTP doesn't always preconnect (if it ever does...)
      # so we can't catch connection error before we send the first request.
      # If we send it unsuccessfully due to lack of connection, we want to keep
      # the counter for backoff. Only if we succeed do we want to reset backoff.
      # This is unlike other client types, which preconnect, and thus can reset
      # the counter immediately upon a successful connection.
      assert @state.is_a?(Busy)
      @state = Up.new(attempt: 0u32)

      self
    end

    def rewrite(observation : ClientRequestRejected) : Entity?
      return self unless @id == observation.id

      @rejected_requests << observation.request
      self
    end

    def rewrite(observation : Observation) : Entity?
      self
    end

    # Announces *outstanding requests* for the next epoch.
    #
    # *requests* should provide the set of all requests known to the caller.
    # *outsanding requests* are then requests the caller has not received
    # a response for yet.
    def step(requests : Set(Term), outstanding_requests : Set(Term)) : Nil
      # Forget requests that the circuit got rid of.
      @rejected_requests &= requests

      # Don't execute accepted and rejected requests.
      outstanding_requests -= @rejected_requests
      return if outstanding_requests.empty?

      # TODO: Right now, we don't add or remove requests to the batch that is
      # already running. Instead, we wait until the batch finishes. Thus we only
      # need to handle added requests. This is a very naive implementation.
      # Ideally we want to launch/cancel parallel requests here based
      # on changes to the request set.
      return unless up = @state.as?(Up)

      @control << OutboundRequestSet.new(outstanding_requests)
      @state = Busy.new(up.attempt)
    end
  end
end
