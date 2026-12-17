module Ww::MxRack
  extend self
end

module Ww::MxRack
  # A WwML document that you can read at arbitrary points in time using `latest`.
  #
  # Calls `PathService` under the hood, so most reads hit the cache.
  #
  # NOTE: To enable live-reloading on file change, subscribe to path(s) of interest
  # using `PathMonitorService`.
  class LiveDocument
    def initialize(@path : NormalPath, @entity : String = "document")
      @blob = Term::Blob.new("")
      @digest = @blob.digest
      @document = ML.document(@blob.to_string)
      @prev = @document
      @promise = PathService.read(@path)
    end

    alias Report = Reused | ReusedWithWarn | ReusedWithErr | Loaded

    defrecord Reused, document : Term
    defrecord ReusedWithWarn, document : Term, message : String
    defrecord ReusedWithErr, document : Term, message : String
    defrecord Loaded, prev : Term, document : Term, message : String

    FORCED_REMOTE_HEADS = Set{Term.of(:slot), Term.of(:rule), Term.of(:backmap)}

    # An implementation of a very simple three-way merge with MxRack-specific heuristics.
    #
    # EXPERIMENTAL: This is by no means a general three-way merge or diff, nor is it
    # expected to handle all edge cases properly. Use with care. The algorithm can be
    # considered "fuzzy" in the sense that its heuristics may misinterpret things
    # and be stricter than expected (preferring *remote* over merging with *local*).
    def self.merge3?(reference : Term, local : Term, remote : Term) : Term?
      # Fast paths.
      return remote if local == reference
      return local if remote == reference
      return local if local == remote

      # Heuristic: If both are dicts and their heads are different symbols,
      # prefer remote. E.g.:
      #
      #   L: (slot (X) 100)
      #   R: (group (slot (X)) (slot (X)))
      #
      # Merging conventionally makes very little sense here, and would produce:
      #
      #   M: (group (slot (X)) 100 (slot (X)))
      #
      # Instead, we prefer remote:
      #
      #   M: (group (slot (X)) (slot (X)))
      #
      # We still prefer a conventional merge if both local and remote agree on
      # the itemsize with the reference.
      #
      # For changes that look like slot changes, we prefer *remote*.
      pass do
        next unless {reference, local, remote}.all?(&.type.dict?)
        next unless head0 = local.items.first?
        next unless head1 = remote.items.first?
        next unless head0.type.symbol? && head1.type.symbol?

        if head0 == head1
          return remote if head0.in?(FORCED_REMOTE_HEADS)
          next
        end

        next if reference.itemsize == local.itemsize && reference.itemsize == remote.itemsize
        return remote
      end

      # Produce diffs.
      local_diff = Term.diff?(reference, local, depth_limit: 1u32)
      remote_diff = Term.diff?(reference, remote, depth_limit: 1u32)
      return unless local_diff && remote_diff

      table = {} of Term => Term | {Term, Term}

      local_diff = local_diff.compact_map do |action|
        assert action.prefix.empty?

        case action
        when Term::Diff::WithItem
          key = Term.of(action.index)
          value = action.item
        when Term::Diff::WithPair
          key = action.key
          value = action.value
        else
          next action
        end

        case current = table[key]?
        in Nil
          table[key] = value
        in Term
          table[key] = {current, value}
        in Tuple(Term, Term)
          raise KeyError.new
        end

        nil # omit
      end

      remote_diff = remote_diff.compact_map do |action|
        assert action.prefix.empty?

        case action
        when Term::Diff::WithItem
          key = Term.of(action.index)
          value = action.item
        when Term::Diff::WithPair
          key = action.key
          value = action.value
        else
          next action
        end

        case current = table[key]?
        in Nil
          table[key] = value
        in Term
          table[key] = {current, value}
        in Tuple(Term, Term)
          raise KeyError.new
        end

        nil # omit
      end

      reference1 = reference

      table.each do |key, value|
        if value.is_a?(Term)
          reference1 = reference1.with(key, value)
          next
        end

        # Merge recursively.
        l, r = value
        return unless merged = merge3?(reference[key], l, r)

        reference1 = reference1.with(key, merged)
      end

      # Apply the rest of mutations.
      mutation = Term::Diff::Mutation.new
      local_diff.each { |action| mutation << action }
      remote_diff.each { |action| mutation << action }

      Term.of(mutation.apply(reference1.as_d))
    end

    # Returns the latest version of the document.
    def latest : Report
      unless response = @promise.poll?
        # Not available yet
        return Reused.new(@document)
      end

      if response.is_a?(Promise::Rejected)
        # Refresh promise.
        @promise = PathService.read(@path)
        return ReusedWithWarn.new(@document, "#{@entity} on disk lost or absent, running from memory")
      end

      reading = response.unwrap

      begin
        if reading.is_a?(PathService::Absent)
          return ReusedWithWarn.new(@document, "#{@entity} on disk lost or absent, running from memory")
        end

        if reading.is_a?(PathService::DigestReading)
          return ReusedWithWarn.new(@document, "#{@entity} on disk is too large to load, running from memory")
        end

        if @digest == reading.blob.digest
          return Reused.new(@document)
        end

        unless reading.blob.utf8?
          return ReusedWithErr.new(@document, "#{@entity} is not valid UTF-8, running from memory")
        end

        string = reading.blob.to_string

        begin
          successor = ML.document(string)
        rescue e : ML::SyntaxError
          return ReusedWithErr.new(@document, "#{@entity} is not valid WwML: #{e.message}; running from memory")
        end

        @digest = reading.blob.digest
        if @document == successor
          return Reused.new(@document)
        end

        prev, @document = @document, successor
        Loaded.new(prev, @document, "loaded #{@entity} from disk")
      ensure
        # Refresh promise.
        @promise = PathService.read(@path)
      end
    end
  end

  # A simple wrapper around `Term` to avoid ABA.
  class VersionedTerm
    getter version : UInt64

    def initialize(initial @term : Term)
      @version = 0u64
    end

    # Returns the latest term.
    def latest : Term
      @term
    end

    # Updates the term. Returns *successor*.
    def set(successor : Term) : Term
      if @term == successor
        return @term
      end

      @version += 1
      @term = successor
    end
  end
end

# TODO: recognize.cr

module Ww::MxRack
  # Representation of the `mxrack.site` node.
  class Site
    include Rack::IGnd

    getter original : Term

    def initialize(@original)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigSite
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  # Representation of the `mxrack.visual` node.
  class Visual
    include Rack::IGnd

    getter original : Term
    getter templateQ : Term

    def initialize(@original, @templateQ)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigVisual
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  # Representation of the `mxrack.p` node.
  class VisualPrint
    include Rack::IGnd

    getter original : Term
    getter offspring : Slice(Visualize::Node)

    def initialize(@original, @offspring)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigVisualPrint
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  # Representation of the `mxrack.argv` node.
  class ArgvLeaf
    include Rack::IGnd

    getter original : Term

    def initialize(@original)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigArgvLeaf
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  # Representation of the `mxrack.ensemble` node.
  class Ensemble
    include Rack::IGroup

    getter original_dict : Term::Dict
    getter fanout : Rack::NodeFanout

    def initialize(@original_dict, @fanout)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigEnsemble
    end

    def map(& : Rack::Node -> Rack::Node) : Ensemble
      Ensemble.new(@original_dict, @fanout.map { |child| yield child })
    end
  end

  # Representation of the `mxrack.widget` node.
  class Widget
    include Rack::IGroup

    getter original_dict : Term::Dict
    getter fanout : Rack::NodeFanout

    def initialize(@original_dict, @fanout)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigWidget
    end

    def map(& : Rack::Node -> Rack::Node) : Widget
      Widget.new(@original_dict, @fanout.map { |child| yield child })
    end
  end

  # Representation of the `mxrack.window` node.
  class WindowGroup
    include Rack::IGroup

    getter original_dict : Term::Dict
    getter key : Term
    getter fanout : Rack::NodeFanout

    def initialize(@original_dict, @key, @fanout)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigWindowGroup
    end

    # Calls *fn* with each *container*-owned node of type `T` and its address (i.e.,
    # doesn't descend into subwindows).
    def self.each_subordinate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, container : Rack::IParent, cls : T.class, &fn : T, Rack::NodeAddr ->) : Nil forall T
      summary = Rack.summarize(container)
      return unless summary.includes?(T)

      container.fanout.each_node_with_key do |child, key|
        each_subordinate_rec(hg, addr.append(key), child, fn)
      end
    end

    private def self.each_subordinate_rec(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node, fn : T, Rack::NodeAddr ->) : Nil forall T
      if node.is_a?(T)
        fn.call(node, addr)
        return
      end

      # Do not descend into subwindows.
      return if node.is_a?(WindowGroup)

      case node
      in Rack::IInert, Rack::IGnd
      in Rack::Mixture, Rack::Scope
        each_subordinate_rec(hg, addr, node.successor, fn)
      in Rack::IParent
        summary = Rack.summarize(node)
        return unless summary.includes?(T)

        node.fanout.each_node_with_key do |child, key|
          each_subordinate_rec(hg, addr.append(key), child, fn)
        end
      in Rack::Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(T)
        return unless node.passable?(hg, addr)

        each_subordinate_rec(hg, addr, node.successor, fn)
      end
    end

    def self.query?(hg : Rack::Hypergraph, query : Indexable(Term), root : Rack::Root) : {WindowGroup, Rack::NodeAddr}?
      addr = Rack::NodeAddr.empty
      path = Slice(Term).empty
      query?(hg, addr, query, path, root)
    end

    private def self.query?(hg : Rack::Hypergraph, addr : Rack::NodeAddr, query : Indexable(Term), path : Slice(Term), node : Rack::Node) : {WindowGroup, Rack::NodeAddr}?
      if node.is_a?(WindowGroup)
        path = path.append(node.key)
        if query.equals?(path) { |l, r| l == r }
          return node, addr
        end
      end

      case node
      in Rack::IInert, Rack::IGnd
      in Rack::Mixture, Rack::Scope
        query?(hg, addr, query, path, node.successor)
      in Rack::IParent
        summary = Rack.summarize(node)
        return unless summary.includes?(WindowGroup)

        node.fanout.each_node_with_key do |child, key|
          next unless needle = query?(hg, addr.append(key), query, path, child)
          return needle
        end
      in Rack::Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(WindowGroup)
        return unless node.passable?(hg, addr)

        query?(hg, addr, query, path, node.successor)
      end
    end

    def map(& : Rack::Node -> Rack::Node) : WindowGroup
      WindowGroup.new(@original_dict, @key, @fanout.map { |child| yield child })
    end
  end

  # Representation of the `mxrack.theme` node.
  class ThemeMixin
    include Rack::IGnd

    getter original : Term
    getter contribution : Term::Dict

    # :nodoc:
    def initialize(@original, @contribution)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigThemeMixin
    end

    # Recognizes a theme mixin definition *defn*.
    #
    # Theme mixins are of the form:
    #
    # ```wwml
    # var0: expr0 ;; Nitrene expression
    # var1: expr1 ;; Nitrene expression
    # ...
    # varN: exprN ;; Nitrene expression
    #
    # (keypath0_*): expr0 ;; Nitrene expression
    # (keypath1_*): expr1 ;; Nitrene expression
    # ...
    # (keypathN_*): exprN ;; Nitrene expression
    # ```
    #
    # For example:
    #
    # ```wwml
    # base: "#191724"
    # surface: "#1f1d2e"
    #
    # ((table colors) "ui-base"): base
    # ((table colors) "ui-surface"): surface
    # ```
    def self.new(original : Term) : ThemeMixin
      unless defn = original.as_d?
        return new(original, Term[])
      end

      vars = Term::Dict.build do |commit|
        defn.each_entry(in: Term::Dict.pairspart) do |key, value|
          next unless key.type.symbol?

          commit.with(key, Nitrene.eval(Term[], value))
        end
      end

      contribution = Term::Dict.build do |commit|
        defn.each_entry do |key, expr|
          next unless key.type.dict?

          commit.with(key, Nitrene.eval(vars, expr))
        end
      end

      new(original, contribution)
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  # Representation of the `mxrack.mouse` node.
  abstract class Mouse
    include Rack::IGnd

    getter original : Term

    def initialize(@original, @filter : UInt64?)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigMousePositionAlways |
        Rack::NodeSignature::SigMousePositionDrag |
        Rack::NodeSignature::SigMousePositionNever
    end

    def self.pressed?(model : Term | Term::Dict) : Bool
      return false unless model = model.as_d?

      model.includes?(:left) ||
        model.includes?(:right) ||
        model.includes?(:middle) ||
        model.includes?(:back) ||
        model.includes?(:forward)
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end

    def accepts?(mouse_id : UInt64) : Bool
      @filter.in?(nil, mouse_id)
    end

    # E.g. `(mouse *)`
    class PositionNever < Mouse
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMousePositionNever
      end
    end

    # E.g. `(mouse * position: always)`
    class PositionAlways < Mouse
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMousePositionAlways
      end
    end

    # E.g. `(mouse * position: drag)`
    class PositionDrag < Mouse
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMousePositionDrag
      end
    end
  end

  # Representation of the `mxrack.input` and `mxrack.keyboard` node.
  abstract class Input
    include Rack::IGnd

    getter original : Term
    getter keys : Slice(Key)
    getter? runic : Bool

    def initialize(@original, @keys, @runic)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigInputInactive |
        Rack::NodeSignature::SigInputActive |
        Rack::NodeSignature::SigInputWanted |
        Rack::NodeSignature::SigInputAlwaysActive |
        Rack::NodeSignature::SigInputAlwaysInactive |
        Rack::NodeSignature::SigInputSeized
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end

    defrecord Key, index : UInt32, repr : Term

    module Focusable
      def self.signature : Rack::NodeSignature
        # NOTE: Must be in sync with includer signatures!
        Rack::NodeSignature::SigInputInactive |
          Rack::NodeSignature::SigInputActive
      end
    end

    module KeyReceiver
      def self.signature : Rack::NodeSignature
        # NOTE: Must be in sync with includer signatures!
        Rack::NodeSignature::SigInputActive |
          Rack::NodeSignature::SigInputAlwaysActive |
          Rack::NodeSignature::SigInputSeized
      end
    end

    class Inactive < Input
      include Focusable

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigInputInactive
      end
    end

    class Active < Input
      include Focusable
      include KeyReceiver

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigInputActive
      end
    end

    class Wanted < Input
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigInputWanted
      end
    end

    class AlwaysActive < Input
      include KeyReceiver

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigInputAlwaysActive
      end
    end

    class AlwaysInactive < Input
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigInputAlwaysInactive
      end
    end

    class Seized < Input
      include KeyReceiver

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigInputSeized
      end
    end
  end

  abstract class Mousearea
    include Rack::IGnd

    defrecord Mouse, index : UInt32, id : UInt64

    enum Opacity
      Transparent
      Fallthrough
      Opaque

      def self.quote(opacity : Opacity) : Term
        case opacity
        in .transparent? then Term.of(:transparent)
        in .fallthrough? then Term.of(:fallthrough)
        in .opaque?      then Term.of(:opaque)
        end
      end

      def self.unquote?(term : Term) : Opacity?
        case term
        when Term.of(:transparent) then Opacity::Transparent
        when Term.of(:fallthrough) then Opacity::Fallthrough
        when Term.of(:opaque)      then Opacity::Opaque
        end
      end
    end

    getter original : Term
    getter mice : Slice(Mouse)
    getter opacity : Opacity

    def initialize(@original, @mice, @opacity)
    end

    def self.signature : Rack::NodeSignature
      PositionNever.signature | PositionDrag.signature | PositionAlways.signature
    end

    # Represents a mousearea `Hit` that was made by a specific mouse, namely
    # one with the given *mouse id*.
    defrecord MouseHit, mouse_id : UInt64, mousearea : Hit

    defrecord Hit,
      id : NodeId,
      opacity : Mousearea::Opacity,
      point : Scenery::Point

    enum HitOpacity
      Transparent
      Opaque
    end

    private def self.hits3(node : Scenery::HitEmpty) : {Slice(Hit), Slice(Hit), HitOpacity}
      {Slice(Hit).empty, Slice(Hit).empty, HitOpacity::Transparent}
    end

    private def self.hits3(node : Scenery::HitTextLeaf | Scenery::HitLeaf) : {Slice(Hit), Slice(Hit), HitOpacity}
      {Slice(Hit).empty, Slice(Hit).empty, HitOpacity::Opaque}
    end

    private def self.hits3(node : Scenery::HitAreaLeaf) : {Slice(Hit), Slice(Hit), HitOpacity}
      pass do
        next unless info = node.payload.as_itemsonly_d?
        next unless info.itemsize == 2

        idQ, opacityQ = info
        next unless id = NodeId.unquote?(idQ)
        next unless opacity = Mousearea::Opacity.unquote?(opacityQ)

        hit = Hit.new(id, opacity, node.part.tl)

        case opacity
        in .transparent?
          return Slice[hit], Slice(Hit).empty, HitOpacity::Transparent
        in .fallthrough?
          return Slice(Hit).empty, Slice[hit], HitOpacity::Transparent
        in .opaque?
          return Slice[hit], Slice(Hit).empty, HitOpacity::Opaque
        end
      end

      {Slice(Hit).empty, Slice(Hit).empty, HitOpacity::Transparent}
    end

    private def self.hits3(node : Scenery::HitGroup) : {Slice(Hit), Slice(Hit), HitOpacity}
      ordinary_hits = Pf::Kit.stack_array(Hit)
      fallthrough_hits = Pf::Kit.stack_array(Hit)

      # Iterate in front-to-back order.
      node.children.reverse_each do |child|
        ordinary_child_hits, fallthrough_child_hits, opacity = hits3(child)
        ordinary_hits.concat(ordinary_child_hits)
        fallthrough_hits.concat(fallthrough_child_hits)

        case opacity
        in .transparent?
        in .opaque?
          return ordinary_hits.to_unsafe_readonly_slice!, fallthrough_hits.to_unsafe_readonly_slice!, HitOpacity::Opaque
        end
      end

      {ordinary_hits.to_unsafe_readonly_slice!, fallthrough_hits.to_unsafe_readonly_slice!, HitOpacity::Transparent}
    end

    # Returns information about mouseareas that are currently hovered over (hit),
    # according to the given Scenery hit tree *node*.
    def self.hits(node : Scenery::HitNode) : Slice(Hit)
      ordinary_hits, fallthrough_hits, _ = hits3(node)

      # If there's no ordinary (opaque) mousearea hit, then return transparent
      # and fallthrough ones (if any).
      if ordinary_hits.all?(&.opacity.transparent?)
        return ordinary_hits + fallthrough_hits
      end

      ordinary_hits
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end

    # NOTE: We do it the brute-force way. I don't think overcomplicating this
    # is worthwhile...

    module PositionNever
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionNeverWithMice |
          Rack::NodeSignature::SigMouseareaPositionNeverWithoutMice
      end
    end

    module PositionDrag
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionDragWithMice |
          Rack::NodeSignature::SigMouseareaPositionDragWithoutMice
      end
    end

    module PositionAlways
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionAlwaysWithMice |
          Rack::NodeSignature::SigMouseareaPositionAlwaysWithoutMice
      end
    end

    module WithMice
      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionNeverWithMice |
          Rack::NodeSignature::SigMouseareaPositionDragWithMice |
          Rack::NodeSignature::SigMouseareaPositionAlwaysWithMice
      end
    end

    class PositionNeverWithoutMice < Mousearea
      include PositionNever

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionNeverWithoutMice
      end
    end

    class PositionNeverWithMice < Mousearea
      include PositionNever
      include WithMice

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionNeverWithMice
      end
    end

    class PositionDragWithoutMice < Mousearea
      include PositionDrag

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionDragWithoutMice
      end
    end

    class PositionDragWithMice < Mousearea
      include PositionDrag
      include WithMice

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionDragWithMice
      end
    end

    class PositionAlwaysWithoutMice < Mousearea
      include PositionAlways

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionAlwaysWithoutMice
      end
    end

    class PositionAlwaysWithMice < Mousearea
      include PositionAlways
      include WithMice

      def self.signature : Rack::NodeSignature
        Rack::NodeSignature::SigMouseareaPositionAlwaysWithMice
      end
    end
  end

  # Representation of the `step` function variant of the `mxrack.automaton` node.
  class AutomatonStep
    include Rack::IGnd

    getter original : Term
    getter key : Term
    getter inhibitors : Slice(Term)
    getter focus : Term
    getter charge : Term
    getter src : Term
    getter retiring : Term
    getter dst : Term
    getter? last_wrote : Term?

    def initialize(@original, @key, @inhibitors, @focus, @charge, @src, @retiring, @dst, @last_wrote)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigAutomatonStep
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      inhibitors.each do |inhibitor|
        yield inhibitor
      end
      yield focus
      yield charge
      yield src
      yield retiring
      yield dst
    end
  end

  # Representation of the `visualize` function variant of the `mxrack.automaton` node.
  class AutomatonVisualize
    include Rack::IGnd

    getter original : Term
    getter key : Term
    getter src : Term
    getter dst : Term

    def initialize(@original, @key, @src, @dst)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigAutomatonVisualize
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield src
      yield dst
    end
  end

  # Representation of the `print` function variant of the `mxrack.automaton` node.
  class AutomatonPrint
    include Rack::IGnd

    getter original : Term
    getter key : Term
    getter src : Term
    getter dst : Term

    def initialize(@original, @key, @src, @dst)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigAutomatonPrint
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield src
      yield dst
    end
  end

  # Representation of the `manipulate` function variant of the `mxrack.automaton` node.
  class AutomatonManipulate
    include Rack::IGnd

    getter original : Term
    getter key : Term
    getter src : Term
    getter program : Term
    getter dst : Term

    def initialize(@original, @key, @src, @program, @dst)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigAutomatonManipulate
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
      yield src
      yield program
      yield dst
    end
  end

  # The MxRack recognizer: recognizes Rack nodes and MxRack nodes.
  struct Recognizer < Rack::Recognizer
    def recognize!(original : Term) : Rack::Node
      MxRack.recognize!(self, original)
    end
  end

  # Recognizes *original* using the MxRack recognizer, and the children of *original*
  # (if any) using the given *recognizer*.
  def recognize!(recognizer : Rack::Recognizer, original : Term) : Rack::Node
    Term.case(original) do
      matchpi %{(window _* ⍊ key_⋮ main)} do
        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        WindowGroup.new(original.as_d, key, Rack::NodeFanout.new(children, range))
      end

      matchpi %{[box _*]} do
        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Rack::Group.new(original.as_d, Rack::NodeFanout.new(children, range))
      end

      matchpi %{[section _string _*]} do
        childrenQ = original.items.move(2)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 2u32...original.uitemsize
        Rack::Group.new(original.as_d, Rack::NodeFanout.new(children, range))
      end

      matchpi(
        %{(mouse idQ←* ⍊ position_: (%optional never (%any never drag always)))},
        %{(mouse idQ←(%number u64) ⍊ position_: (%optional never (%any never drag always)))},
      ) do
        filter = idQ == Term.of(:*) ? nil : idQ.to(UInt64)

        case position
        when Term.of(:never)  then Mouse::PositionNever.new(original, filter)
        when Term.of(:drag)   then Mouse::PositionDrag.new(original, filter)
        when Term.of(:always) then Mouse::PositionAlways.new(original, filter)
        else
          unreachable
        end
      end

      matchpi(
        %{(head←input _* ⍊ focus: (%optional false focusQ_))},
        %{(head←keyboard _* ⍊ focus: (%optional false focusQ_))},
      ) do
        keysQ = original.items.move(1)
        keys = keysQ.to_compact_readonly_slice do |keyQ, index|
          Term.matchpi?(keyQ, %{[rune _]}, %{[key _]}) do
            # +1 for head, all keys come after it.
            Input::Key.new(1u32 + index.to_u32, keyQ)
          end
        end

        runic = head == Term.of(:input)

        case focusQ
        when Term.of(false)   then Input::Inactive.new(original, keys, runic)
        when Term.of(true)    then Input::Active.new(original, keys, runic)
        when Term.of(:wanted) then Input::Wanted.new(original, keys, runic)
        when Term.of(:always) then Input::AlwaysActive.new(original, keys, runic)
        when Term.of(:seized) then Input::Seized.new(original, keys, runic)
        else
          # `focus: disabled` or unrecognized
          Input::AlwaysInactive.new(original, keys, runic)
        end
      end

      # - a mouse *joins* a mousearea when it enters its visual bounds
      # - a mouse *leaves* a mousearea when it escapes its visual bounds
      # - a mouse with one or more buttons pressed is *captured* by its mousearea
      # - a captured mouse doesn't leave its mousearea when it leaves the mousearea's
      #   bounds. only after the buttons are all released, does the mouse leave its
      #   mousearea -- assuming the buttons are released over a point outside of
      #   the mousearea's visual bounds -- and possibly join another one.
      # - A mousearea offers a live view of mice that are currently over it. A mousearea
      #   is effectively a live collection of models of hardware mice (usually just one mouse).
      #   Each model looks like the standalone mouse device `mxrack.mouse`, except the argument
      #   is not a *filter* but an actual mouse id (so `*` will never appear).
      # - With position: never, each mouse will only provide information about the buttons
      #   that are currently held.
      # - Within a position: drag mousearea, on mouse drag (mouse move with one or more buttons held),
      #   a mouse will provide information about its screen-space position (`l: _number`, `t: _number`)
      #   and its mousearea-space position (`dl: _`, `dt: _`). For the latter, imagine the mousearea
      #   as a transparent box. Mouseareas are affected by layout, have size, and so forth. More importantly,
      #   mouseareas can be occluded: a mousearea underneath a text or a rectangle is said to be *occluded*,
      #   that is, in a sense, invisible, and therefore, it cannot be interacted with. You are expected to
      #   put mouseareas on top of the relevant content, most often using Microfold's `flow-none` or `mxrack.box`,
      #   using the `scenery.z-stack` node, or by other means. All of `l: _`, `t: _`, `dl: _`, and `dt: _`
      #   are cleared when the mouse buttons are released -- assuming the mouse remains over the mousearea.
      # - Within a position: always mousearea, a mouse will provide information about its screen-space (`l: _`, `t: _`)
      #   and mousearea-space position (`dl: _`, `dt: _`) at all times -- subject to standard mousearea semantics, namely,
      #   *while the mouse is over the mousearea*.
      # - Note that while a captured mouse is outside its mousearea's bounds, its `dl: _` and `dt: _` are
      #   not going to be updated.
      # - Mouseareas have *opacity*. *Opacity* defines how a mousearea occludes mouseareas below it.
      # - A *transparent* mousearea doesn't occlude mouseareas below it: it is "penetrable". Both it
      #   and the mousearea(s) below it, if any, receive views of hovering mice.
      # - A *fallthrough* mousearea looks at whether a hovering mouse is hovering over an *opaque*
      #   mousearea below it. If so, it "cedes" the mouse to the lower mousearea. Otherwise, it handles
      #   the mouse itself. If there's a "stack" of fallthrough mouseareas, either an opaque mousearea
      #   at the bottom claims the view of the hovering mouse, or *all* fallthrough mouseareas along
      #   the path do.
      # - An *opaque* mousearea occludes all mouseareas below it.
      matchpi(<<-'WWML') do
      (mousearea _*
        ⍊ position_: (%optional never (%any never drag always))
          opacity_: (%optional opaque (%any transparent fallthrough opaque)))
      WWML
        miceQ = original.items.move(1)
        mice = miceQ.to_compact_readonly_slice do |mouseQ, index|
          Term.matchpi?(mouseQ, %{[mouse id←(%number u64)]}) do
            # +1 for `mousearea`.
            Mousearea::Mouse.new(1u32 + index, id.to(UInt64))
          end
        end

        case opacity
        when Term.of(:transparent)
          opacity = Mousearea::Opacity::Transparent
        when Term.of(:fallthrough)
          opacity = Mousearea::Opacity::Fallthrough
        when Term.of(:opaque)
          opacity = Mousearea::Opacity::Opaque
        else
          unreachable
        end

        case position
        when Term.of(:always)
          if mice.empty?
            Mousearea::PositionAlwaysWithoutMice.new(original, mice, opacity)
          else
            Mousearea::PositionAlwaysWithMice.new(original, mice, opacity)
          end
        when Term.of(:drag)
          if mice.empty?
            Mousearea::PositionDragWithoutMice.new(original, mice, opacity)
          else
            Mousearea::PositionDragWithMice.new(original, mice, opacity)
          end
        else
          if mice.empty?
            Mousearea::PositionNeverWithoutMice.new(original, mice, opacity)
          else
            Mousearea::PositionNeverWithMice.new(original, mice, opacity)
          end
        end
      end

      matchpi %{[site]} do
        Site.new(original)
      end

      matchpi %{[ensemble _*]} do
        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Ensemble.new(original.as_d, Rack::NodeFanout.new(children, range))
      end

      matchpi %{[widget _*]} do
        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Widget.new(original.as_d, Rack::NodeFanout.new(children, range))
      end

      matchpi %{[visual _*]} do
        templateQ = Term.morph(Term.of(original.itemspart), {0, :"^splice"})
        Visual.new(original, templateQ)
      end

      matchpi %{[p @edge_]} do
        offspring = Visualize.print_edge_gnd(original.as_d, edge)
        VisualPrint.new(original, offspring)
      end

      matchpi %{[p (^ expr_)]} do
        offspring = Visualize.print_expr_gnd(original.as_d, expr)
        VisualPrint.new(original, offspring)
      end

      matchpi %{[theme]} do
        ThemeMixin.new(original)
      end

      matchpi %{[argv]} do
        ArgvLeaf.new(original)
      end

      matchpi %{[automaton (@src_ -> (visualize key_) -> @dst_)]} do
        AutomatonVisualize.new(original, key, src, dst)
      end

      matchpi %{[automaton (@src_ -> (print key_) -> @dst_)]} do
        AutomatonPrint.new(original, key, src, dst)
      end

      matchpi %{[automaton (@src_ @program_ -> (manipulate key_) -> @dst_)]} do
        AutomatonManipulate.new(original, key, src, program, dst)
      end

      matchpi %{[automaton ((not (%group inhibitors_ (%past @_ min: 0))) (@focus_ @charge_) @src_ -> (step key_) -> @retiring_ @dst_) _?]} do
        last_wrote = original[2]?
        AutomatonStep.new(original, key, inhibitors.items.to_readonly_slice(&.itself), focus, charge, src, retiring, dst, last_wrote)
      end

      matchpi %{[head_ _*]} do
        continue unless Scenery::KnowledgeBase.parent_head?(head)

        childrenQ = original.items.move(1)
        children = childrenQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        range = 1u32...original.uitemsize
        Rack::Group.new(original.as_d, Rack::NodeFanout.new(children, range))
      end

      otherwise do
        Rack.recognize!(recognizer, original)
      end
    end
  end
end

module Ww::MxRack
  # An automaton's identifier is comprised of key terms of parent automata, in
  # order, followed by the automaton's own key term.
  struct AutomatonId
    include Indexable(Term)

    getter size : Int32

    # :nodoc:
    def initialize(@size, @buffer : Term*)
      assert @size >= 0
    end

    def self.empty : AutomatonId
      new(0, Pointer(Term).null)
    end

    def self.new(keys : Slice(Term)) : AutomatonId
      new(keys.size, keys.to_unsafe)
    end

    def self.[](*keys : Term) : AutomatonId
      new(keys.to_readonly_slice(&.itself))
    end

    def unsafe_fetch(index : Int) : Term
      @buffer[index]
    end

    # :nodoc:
    def to_slice : Slice(Term)
      @buffer.to_slice(@size)
    end

    def rest : AutomatonId
      assert present?
      AutomatonId.new(@size - 1, @buffer + 1)
    end

    def append(id : Term) : AutomatonId
      result = to_slice.append(id)
      AutomatonId.new(result)
    end

    def +(other : AutomatonId) : AutomatonId
      result = to_slice + other.to_slice
      AutomatonId.new(result)
    end

    def inspect(io)
      io << '@'
      join(io, '/')
    end

    def_equals_and_hash to_slice
  end

  # Nodes are identified within a *snapshot* of an MxRack circuit by keeping
  # track of the id of the automaton a node is in, and its address within
  # the automaton.
  #
  # NOTE: Nodes cannot be identified reliably across snapshots (even if
  # the snapshots are consecutive). This means that construction and
  # invalidation of node ids must be carefully reasoned through in
  # the implementation, and node ids must be treated as unstable and
  # temporary; they must not be persisted in any way or form as to cross
  # the snapshot boundary.
  struct NodeId
    getter automaton : AutomatonId
    getter addr : Rack::NodeAddr

    # :nodoc:
    def initialize(@automaton, @addr)
    end

    def self.empty : NodeId
      new(automaton: AutomatonId.empty, addr: Rack::NodeAddr.empty)
    end

    def self.quote(id : NodeId) : Term
      Term.of(id.automaton, id.addr)
    end

    def self.unquote?(idQ : Term) : NodeId?
      Term.matchpi?(idQ, %{(scopeQ←(_*) addrQ←(_*))}) do
        next unless addr = Rack::NodeAddr.new?(addrQ.as_d)
        automaton = AutomatonId.new(scopeQ.items.to_readonly_slice(&.itself))
        new(automaton, addr)
      end
    end

    # NOTE: Appending to `automaton` isn't implemented on purpose: it doesn't make
    # sense to append to it. You should instead create a brand new `NodeId`, and
    # use `AutomatonId#append`.
    def append(key : UInt32) : NodeId
      append(Rack::NodeAddr[key])
    end

    def append(addr : Rack::NodeAddr) : NodeId
      NodeId.new(@automaton, Rack::NodeAddr.concat(@addr, addr))
    end

    def inspect(io)
      @automaton.inspect(io)
      io << ':'
      @addr.join(io, '—')
    end
  end
end

# visualize

module Ww::MxRack
  defcase GlobalWindow,
    key : Term,
    spec : WindowSpec,
    scenery : Term

  def transcribe(form : WindowForm) : Term
    case form
    in .closed?    then Term.of(:closed)
    in .floating?  then Term.of(:floating)
    in .minimized? then Term.of(:minimized)
    in .maximized? then Term.of(:maximized)
    end
  end

  def transcribe(cursor : MouseCursor) : Term
    # If there are multiple aliases we'd just use whichever happens to be
    # the first according to the map.
    term, _ = CURSOR_MAP.find! { |_, candidate| candidate == cursor }
    term
  end

  def transcribe(window : GlobalWindow) : Term
    Term.morph(window.scenery,
      {:key, window.key},
      {:title, window.spec.title},
      {:width, window.spec.width},
      {:height, window.spec.height},
      {:cursor, transcribe(window.spec.cursor)},
      {:backdrop, window.spec.backdrop},
      {:form, transcribe(window.spec.form)},
    )
  end

  def transcribe(windows : Slice(GlobalWindow)) : Term
    result = Term::Dict.build do |commit|
      windows.each do |window|
        commit << transcribe(window)
      end
    end
    Term.of(result)
  end

  # The first step of obtaining a visual projection of a circuit is to *distill*
  # it. The result is a tree that consists of visual and related nodes.
  module Visualize
    extend self

    alias Node = Leaf | Gnd | Site | Mousearea | Visual | Guard | Group |
                 Window | Ensemble | AddrStep | AutomatonIdStep

    # The difference between `Leaf` and `Gnd` is that `Leaf` doesn't require further
    # evaluation (of `Pair`s), whereas `Gnd` does.
    defrecord Leaf, original : Term, questions : Slice(Question)
    defrecord Gnd, original : Term::Dict, questions : Slice(Question), pairs : Slice(Pair)
    defrecord Site
    defrecord Mousearea, opacity : MxRack::Mousearea::Opacity
    defrecord Visual, template : Alloy::CompiledTemplate

    defcase Guard, ref : Rack::Guard, child : Node

    defrecord Group,
      original : Term::Dict,
      children : Slice(Node),
      questions : Slice(Question),
      pairs : Slice(Pair),
      copying: true

    defrecord Window,
      original : Term::Dict,
      key : Term,
      children : Slice(Node),
      questions : Slice(Question),
      pairs : Slice(Pair),
      copying: true

    defrecord Ensemble,
      children : Slice(Node),
      copying: true

    class AddrStep
      getter step : Rack::NodeAddr
      getter successor : Node

      def initialize(@step, @successor)
      end

      def self.wrap(step : Rack::NodeAddr, successor : Node) : Node
        if step.empty? # noop
          return successor
        end

        # Collapse AddrStep-AddrStep into a single AddrStep.
        if successor.is_a?(AddrStep)
          return new(Rack::NodeAddr.concat(step, successor.step), successor.successor)
        end

        new(step, successor)
      end
    end

    class AutomatonIdStep
      getter step : AutomatonId
      getter successor : Node

      def initialize(@step, @successor)
      end

      def self.wrap(step : AutomatonId, successor : Node) : Node
        if step.empty? # noop
          return successor
        end

        # Collapse AutomatonIdStep-AutomatonIdStep into a single AutomatonIdStep.
        if successor.is_a?(AutomatonIdStep)
          return new(step + successor.step, successor.successor)
        end

        new(step, successor)
      end
    end

    defrecord Question, name : Term::Sym

    defrecord Pair, key : Term, value : Edge | Expr, format : (Term -> Term)
    defrecord Edge, term : Term
    defrecord Expr, term : Term

    # Returns the identity format function for `Pair`.
    def identity_fmt : Term -> Term
      ->(term : Term) { term }
    end

    # Returns the `ML.compact` format function for `Pair`.
    def compact_fmt : Term -> Term
      ->(term : Term) do
        term.type.string? ? term : Term.of(ML.compact(term))
      end
    end

    # :nodoc:
    def questions_and_pairs(dict : Term::Dict) : {Slice(Question), Slice(Pair)}
      questions = Pf::Kit.stack_array(Question, 4)
      pairs = Pf::Kit.stack_array(Pair, 4)

      dict.each_entry(in: Term::Dict.pairspart) do |key, value|
        pass do
          next unless keysym = key.as_sym?
          next unless keysym.prefixed_by?('?')

          questions << Question.new(keysym)
        end

        # This is rather hot so we can't afford M1 here. The pattern is roughly:
        #   key: (%any° @expr_ (^ expr_))
        pass do
          next unless candidate = value.as_itemsonly_d?
          next unless candidate.itemsize == 2

          head, _ = candidate

          case head
          when SYM_EDGE # @expr_
            pairs << Pair.new(key, Edge.new(Term.of(value)), format: identity_fmt)
          when SYM_CARET # (^ expr_)
            _, expr = candidate
            pairs << Pair.new(key, Expr.new(expr), format: identity_fmt)
          end
        end
      end

      {questions.to_unsafe_readonly_slice!, pairs.to_unsafe_readonly_slice!}
    end

    # `mxrack.p` nodes call this during recognize() to cache their distilled representations.
    def print_edge_gnd(original : Term::Dict, edge : Term) : Slice(Node)
      questions, pairs = questions_and_pairs(original)
      pair = Pair.new(key: Term.of(1), value: Edge.new(edge), format: compact_fmt)
      pairs = pairs.append(pair)
      gnd = Gnd.new(original, questions, pairs)
      Slice[gnd.as(Node)]
    end

    # :ditto:
    def print_expr_gnd(original : Term::Dict, expr : Term) : Slice(Node)
      questions, pairs = questions_and_pairs(original)
      pair = Pair.new(key: Term.of(1), value: Expr.new(expr), format: compact_fmt)
      pairs = pairs.append(pair)
      gnd = Gnd.new(original, questions, pairs)
      Slice[gnd.as(Node)]
    end

    struct ComponentArray
      alias Fingerprint = UInt128

      # Thes *fingerprint* of this component array used mainly for cache invalidation.
      getter fingerprint : Fingerprint

      def initialize(@components : Slice({Term, Term}))
        buffer = uninitialized UInt8[4096]
        digester = IO::Digest128.new(buffer.to_slice)

        @components.each do |pattern, body|
          # FIXME: Use the stronger Term.digest() in the future (when it's actually stronger!)
          IO::ByteFormat::BigEndian.encode(Term.hashcode(pattern), digester)
          IO::ByteFormat::BigEndian.encode(Term.hashcode(body), digester)
        end

        digester.flush
        @fingerprint = digester.digest
      end

      def to_slice : Slice({Term, Term})
        @components
      end
    end

    private def components!(sink, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node) : Nil
      if node.is_a?(Rack::Rule)
        Term.matchpi?(node.original, %{[rule pattern_ template_]}) do
          # FIXME: We already have compiled M1 pattern and template in *node*, WTF?
          sink << {pattern, template}
        end
        return
      end

      case node
      in Rack::IInert, Rack::IGnd, Rack::Scope, Rack::ICircuit
      in Rack::Mixture
        components!(sink, hg, addr, node.successor)
      in Rack::IGroup
        summary = Rack.summarize(node)
        return unless summary.includes?(Rack::Rule)

        node.fanout.each_node_with_key do |child, key|
          components!(sink, hg, addr.append(key), child)
        end
      in Rack::Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(Rack::Rule)
        return unless node.passable?(hg, addr)

        components!(sink, hg, addr, node.successor)
      end
    end

    # Returns the visual components in *root*.
    def components(root : Rack::Root) : ComponentArray
      sink = Pf::Kit.stack_array({Term, Term}, 32)

      hg = Rack::Hypergraph.new(root)
      addr = Rack::NodeAddr.empty
      root.fanout.each do |node|
        components!(sink, hg, addr, node)
      end

      ComponentArray.new(sink.to_unsafe_readonly_slice!)
    end

    # Returns `true` if *node* is a *visual* node, that is, a node that must be
    # retained for visualization purposes.
    #
    # This function requires a Microfold codex because whether or not a *node* is
    # visual may depend on whether or not it is a Microfold preset node.
    #
    # See `mxrack.[visual]` in the doctool for more info on how visual nodes are found.
    def visual?(microfold : Microfold::Codex, node : Term::Dict) : Bool
      return false unless head = node.items.first?

      # |@ mxrack.[visual]
      #
      # |@summary
      # "Traits" of nodes that make them *visual* for MxRack.

      # |@ mxrack.[visual]
      #
      # |@block
      # A node with a `style` pair is unconditionally a visual node.
      #
      # |@example
      # Leaf:
      # ```wwml
      # (foo style: "bg-red-500")
      # ```
      #
      # Parent:
      # ```wwml
      # (group style: "bg-red-500"
      #   (cell @x 0)
      #   (p @x))
      #
      # (module {} style: "bg-red-500"
      #   (cell @x 0)
      #   (p @x))
      # ```
      if node.includes?(:style)
        return true
      end

      # |@ mxrack.[visual]
      #
      # |@block
      # Style-less groups are **not** visual nodes because they are not necessarily
      # visual -- most often theylre not.
      #
      # |@example
      # The nested group is **not** visual because it does not define a `style: _` (even
      # an empty style would do); so paragraphs render in a row:
      #
      # ```wwml
      # (group style: "flow-row"
      #   (group
      #     (p "A")
      #     (p "B")))
      # ```
      #
      # The moment we add a `style` pair to the nested group it renders the paragraphs
      # in a column:
      #
      # ```wwml
      # (group style: "flow-row"
      #   (group style: "" ;; Added empty `style`
      #     (p "A")
      #     (p "B")))
      # ```
      #
      # This is because the nested group is now treated as a visual node. According
      # to the standard Microfold codex, a `group` is `flow-col` by default, so what
      # we have here, visually, is a row with one element in it, that element being
      # a column of two paragraphs A and B.
      if head == Term.of(:group)
        return false
      end

      # |@ mxrack.[visual]
      #
      # |@block
      # A node with a preset head is a visual node. Whether or not the head of
      # a node is a preset head is determined based on the Microfold codex passed
      # to MxRack. Most often this is the standard Microfold codex, which defines
      # style *presets* for heads `p`, `box`, `h1`, etc.
      #
      # |@example
      # ```wwml
      # (h1 "Hello World")
      # (p "Count is 0")
      # ```
      #
      # In this example, `h1` and `p` are both preset heads (according to the standard
      # Microfold codex), so they are both treated as visual nodes.
      if microfold.preset?(head)
        return true
      end

      # |@ mxrack.[visual]
      #
      # |@block
      # A node with a recognizable Scenery leaf or parent head is a visual node.
      # See `scenery` for a list of Scenery nodes.
      #
      # |@example
      # A Scenery leaf head such as `img` (`scenery.img`) turns the node into
      # a visual node:
      #
      # ```wwml
      # (img src: (uri "https://picsum.photos/300/300"))
      # ```
      #
      # Similarly, a Scenery parent head such as `x-stack` (`scenery.stack`) turns
      # it into a visual node:
      #
      # ```wwml
      #  (x-stack
      #    (cell @x "A") ;; < These are non-visual so they are dropped when visualizing the circuit.
      #    (cell @y "B") ;; <
      #    (cell @z "C") ;; <
      #    (p @x)  ;; <
      #    (p @y)  ;; <
      #    (p @z)) ;; < Whereas these are visual so they are retained.
      # ```
      if Scenery::KnowledgeBase.leaf_head?(head) || Scenery::KnowledgeBase.parent_head?(head)
        return true
      end

      false
    end

    # :ditto:
    def visual?(microfold : Microfold::Codex, node : Term) : Bool
      return false unless dict = node.as_d?

      visual?(microfold, dict)
    end

    alias DistillCache = DependentCache({ComponentArray::Fingerprint, Term}, Slice(Node))

    private def distill(node : Term) : Leaf | Gnd
      unless dict = node.as_d?
        return Leaf.new(node, Slice(Question).empty)
      end

      questions, pairs = questions_and_pairs(dict)
      pairs.empty? ? Leaf.new(node, questions) : Gnd.new(dict, questions, pairs)
    end

    defrecord DistillContext, cache : DistillCache, microfold : Microfold::Codex

    # Handles visual inert nodes such as `(p "Hello World")`.
    def distill(ctx : DistillContext, components : ComponentArray, node : Rack::IInert) : Slice(Node)
      unless visual?(ctx.microfold, node.original)
        return Slice(Node).empty
      end

      Slice(Node).of(distill(node.original))
    end

    # Handles the `mxrack.site` ground node.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::Site) : Slice(Node)
      Slice[Site.new.as(Node)]
    end

    # Handles the `mxrack.mousearea` ground node.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::Mousearea) : Slice(Node)
      Slice[Mousearea.new(node.opacity).as(Node)]
    end

    private def distill!(ctx : DistillContext, components : ComponentArray, node : MxRack::Visual) : Slice(Node)
      template = Alloy.compile(Alloy.recognize(node.templateQ, components.to_slice))
      visual = Visual.new(template)
      Slice[visual.as(Node)]
    end

    # Handles the `mxrack.visual` ground node.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::Visual) : Slice(Node)
      ctx.cache.put_if_absent({components.fingerprint, node.original}) do
        distill!(ctx, components, node)
      end
    end

    # Handles the `mxrack.p` ground node.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::VisualPrint) : Slice(Node)
      node.offspring # We cache Node offspring of (p @x) and similar in recognize!().
    end

    # Handles visual ground nodes.
    def distill(ctx : DistillContext, components : ComponentArray, node : Rack::IGnd) : Slice(Node)
      unless visual?(ctx.microfold, node.original)
        return Slice(Node).empty
      end

      Slice(Node).of(distill(node.original))
    end

    # Handles mixture and scope nodes.
    def distill(ctx : DistillContext, components : ComponentArray, node : Rack::Mixture | Rack::Scope) : Slice(Node)
      distill(ctx, components, node.successor)
    end

    private def distill!(ctx : DistillContext, components : ComponentArray, node : MxRack::Ensemble) : Slice(Node)
      children = Pf::Kit.stack_array(Node)
      node.fanout.each_node_with_key do |child, key|
        distill(ctx, components, child).each do |distilled_child|
          children << AddrStep.wrap(Rack::NodeAddr[key], distilled_child)
        end
      end

      ensemble = Ensemble.new(children.to_unsafe_readonly_slice!)
      Slice[ensemble.as(Node)]
    end

    # Handles the `mxrack.ensemble` group node.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::Ensemble) : Slice(Node)
      ctx.cache.put_if_absent({components.fingerprint, node.original}) do
        distill!(ctx, components, node)
      end
    end

    private def distill!(ctx : DistillContext, components : ComponentArray, node : MxRack::WindowGroup) : Slice(Node)
      children = Pf::Kit.stack_array(Node)
      node.fanout.each_node_with_key do |child, key|
        distill(ctx, components, child).each do |distilled_child|
          children << AddrStep.wrap(Rack::NodeAddr[key], distilled_child)
        end
      end

      questions, pairs = questions_and_pairs(node.original_dict)
      window = Window.new(node.original_dict, node.key, children.to_unsafe_readonly_slice!, questions, pairs)
      Slice[window.as(Node)]
    end

    # Handles the `mxrack.window` group node.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::WindowGroup) : Slice(Node)
      ctx.cache.put_if_absent({components.fingerprint, node.original}) do
        distill!(ctx, components, node)
      end
    end

    private def distill!(ctx : DistillContext, components : ComponentArray, node : Rack::IParent) : Slice(Node)
      children = Pf::Kit.stack_array(Node)
      node.fanout.each_node_with_key do |child, key|
        distill(ctx, components, child).each do |distilled_child|
          children << AddrStep.wrap(Rack::NodeAddr[key], distilled_child)
        end
      end

      unless visual?(ctx.microfold, node.original)
        return children.to_unsafe_readonly_slice!
      end

      questions, pairs = questions_and_pairs(node.original_dict)
      group = Group.new(node.original_dict, children.to_unsafe_readonly_slice!, questions, pairs)
      Slice[group.as(Node)]
    end

    # Handles group and circuit nodes.
    def distill(ctx : DistillContext, components : ComponentArray, node : Rack::IParent) : Slice(Node)
      ctx.cache.put_if_absent({components.fingerprint, node.original}) do
        distill!(ctx, components, node)
      end
    end

    # Handles `rack.guard` nodes. Guards can affect visuals (visuals shouldn't permeate
    # an impassable guard) so we have to keep track of them.
    def distill(ctx : DistillContext, components : ComponentArray, node : Rack::Guard) : Slice(Node)
      distill(ctx, components, node.successor).to_readonly_slice do |distilled_successor|
        Guard.new(node, distilled_successor).as(Node)
      end
    end

    # FIXME: Do not use exceptions for control flow!
    private class EvalAborted < Exception
      @callstack = CallStack.empty
    end

    # The eval function we pass to Nitrene which it then calls whenever it wants
    # us to evaluate a term. More specifically, this is a *composite* function,
    # although there is no difference at this level.
    #
    # So when Nitrene asks us to evaluate a term, and that term is an edge, we
    # use the hypergraph to determine the value at the edge, and return that
    # to Nitrene. If the edge does not exist we blow up with `EvalAborted`.
    private def evalf(hg : Rack::Hypergraph, addr : Rack::NodeAddr) : Nitrene::Eval
      Nitrene::Eval.new do |it, vars, expr|
        # (edge _)  (edge? _)
        next Nitrene.inert unless dict = expr.as_d?
        next Nitrene.inert unless dict.itemsonly?
        next Nitrene.inert unless dict.itemsize == 2
        next Nitrene.inert unless dict.probably_includes_any?(SYM_EDGE, SYM_EDGEP)

        head, _ = dict

        case head
        when SYM_EDGE # (edge _), more freq than EDGEP
          value = hg.occupied_place?(addr, expr).try(&.value)
          value || raise EvalAborted.new
        when SYM_EDGEP # (edge? _)
          _, name = expr
          edge = Term.of(:edge, name)
          value = hg.place?(addr, edge).try(&.value?)
          value ? Term.of(:some, value) : Term.of(:none)
        else
          Nitrene.inert
        end
      end
    end

    # :nodoc:
    def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Term::Dict, pairs : Slice(Pair)) : Term::Dict
      if pairs.empty?
        return node
      end

      node.transaction do |commit|
        it = Nitrene::Interpreter.new(
          Nitrene.primitive,
          Nitrene.either(evalf(hg, addr), Nitrene.composite),
        )

        pairs.each do |pair|
          expr = pair.value.term

          begin
            vars = Term[]
            result = Nitrene.eval(it, vars, expr)

            # For example:
            #   (cell @name "Bob")
            #   (cell @hover true)
            #   (p "Hello" ⏏hover: ^@hover⏏)            -> (p "Hello" ⏏hover: true⏏)
            #   (p "Hello" ⏏hover: ^(= @name "Alice")⏏) -> (p "Hello" ⏏hover: false⏏)
            commit.with(pair.key, pair.format.call(result))
          rescue EvalAborted
            # Omit if any edge is undefined. For example:
            #   (module {}
            #     (p "Hello" ⏏hover: ^@hover⏏)) -> (p "Hello")
            commit.without(pair.key)
          end
        end
      end
    end

    alias NodeInstance = Leaf | Site | Mousearea | Group | Window | Ensemble | AddrStep | AutomatonIdStep

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Leaf | Site | Mousearea) : Slice(NodeInstance)
      Slice[node.as(NodeInstance)]
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Gnd) : Slice(NodeInstance)
      instance = instantiate(hg, addr, node.original, node.pairs)
      leaf = Leaf.new(Term.of(instance), node.questions)
      Slice[leaf.as(NodeInstance)]
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Visual) : Slice(NodeInstance)
      rep = Alloy.render_rep(node.template, composite: evalf(hg, addr))
      rep.to_readonly_slice { |instance| Leaf.new(instance, Slice(Question).empty).as(NodeInstance) }
    rescue EvalAborted
      Slice(NodeInstance).empty
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Guard) : Slice(NodeInstance)
      unless node.ref.passable?(hg, addr)
        return Slice(NodeInstance).empty
      end

      instantiate(hg, addr, node.child)
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Ensemble) : Slice(NodeInstance)
      offspring = Pf::Kit.stack_array(Node)

      node.children.each do |child|
        instances = instantiate(hg, addr, child)
        offspring.concat(instances)
      end

      group = node.copy_with(children: offspring.to_unsafe_readonly_slice!)
      Slice[group.as(NodeInstance)]
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Group | Window) : Slice(NodeInstance)
      offspring = Pf::Kit.stack_array(Node)

      node.children.each do |child|
        instances = instantiate(hg, addr, child)
        offspring.concat(instances)
      end

      instance = instantiate(hg, addr, node.original, node.pairs)
      group = node.copy_with(original: instance, children: offspring.to_unsafe_readonly_slice!)
      Slice[group.as(NodeInstance)]
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : AddrStep) : Slice(NodeInstance)
      instances = instantiate(hg, Rack::NodeAddr.concat(addr, node.step), node.successor)
      instances.to_readonly_slice do |instance|
        AddrStep.wrap(node.step, instance).as(NodeInstance)
      end
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : AutomatonIdStep) : Slice(NodeInstance)
      instances = instantiate(hg, Rack::NodeAddr.empty, node.successor)
      instances.to_readonly_slice do |instance|
        AutomatonIdStep.wrap(node.step, instance).as(NodeInstance)
      end
    end

    # *Instantiates* the given *distilled roots*.
    #
    # Instantiation eliminates `Gnd`, `Guard`, and `Visual` nodes by replacing them
    # with `Leaf`. The result is a list of corresponding *instance roots*.
    #
    # Note that while the roots themselves are typed `NodeInstance`, their children
    # and so forth are still `Node`s. But they are guaranteed to be `NodeInstance`.
    # You will have to do some casting of `Node`s to `NodeInstance` at the edges.
    # We do this to avoid constructing brand new NodeInstance trees all the time
    # (especially when its subtrees don't actually need instantiation).
    def instantiate(hg : Rack::Hypergraph, distilled_roots : Slice(Node)) : Slice(NodeInstance)
      offspring = Pf::Kit.stack_array(NodeInstance)

      distilled_roots.each do |node|
        instances = instantiate(hg, Rack::NodeAddr.empty, node)
        offspring.concat(instances)
      end

      offspring.to_unsafe_readonly_slice!
    end

    alias SituatedNode = SituatedLeaf | SituatedMousearea | SituatedGroup | SituatedWindow

    defrecord SituatedLeaf, id : NodeId, original : Term, questions : Slice(Question)
    defrecord SituatedMousearea, id : NodeId, opacity : MxRack::Mousearea::Opacity

    defrecord SituatedGroup,
      id : NodeId,
      head : Term,
      children : Slice(SituatedNode),
      questions : Slice(Question),
      pairspart : Term::Dict,
      copying: true

    defrecord SituatedWindow,
      id : NodeId,
      key : Term,
      children : Slice(SituatedNode),
      questions : Slice(Question),
      pairspart : Term::Dict,
      copying: true

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : Leaf) : Slice(SituatedNode)
      leaf = SituatedLeaf.new(id, node.original, node.questions)
      Slice[leaf.as(SituatedNode)]
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : Site) : Slice(SituatedNode)
      arg = argq.shift?
      arg ? Slice[arg] : Slice(SituatedNode).empty
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : Mousearea) : Slice(SituatedNode)
      mousearea = SituatedMousearea.new(id, node.opacity)
      Slice[mousearea.as(SituatedNode)]
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : Group) : Slice(SituatedNode)
      unless head = node.original.items.first?
        return Slice(SituatedNode).empty # ?!
      end

      situated = Pf::Kit.stack_array(SituatedNode, 8)
      node.children.each do |child|
        assert child.is_a?(NodeInstance)
        situated.concat(situate(id, argq, child))
      end

      group = SituatedGroup.new(id, head, situated.to_unsafe_readonly_slice!, node.questions, node.original.pairspart)
      Slice[group.as(SituatedNode)]
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : Window) : Slice(SituatedNode)
      situated = Pf::Kit.stack_array(SituatedNode, 8)
      node.children.each do |child|
        assert child.is_a?(NodeInstance)
        situated.concat(situate(id, argq, child))
      end

      window = SituatedWindow.new(id, node.key, situated.to_unsafe_readonly_slice!, node.questions, node.original.pairspart)
      Slice[window.as(SituatedNode)]
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : Ensemble) : Slice(SituatedNode)
      unless body = node.children.first?
        return Slice(SituatedNode).empty
      end

      assert body.is_a?(NodeInstance)

      subargq = Deque(SituatedNode).new

      args = node.children.rest
      args.each do |arg|
        assert arg.is_a?(NodeInstance)
        subargq.concat(situate(id, argq, arg))
      end

      situate(id, subargq, body)
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : AddrStep) : Slice(SituatedNode)
      assert successor = node.successor.as?(NodeInstance)
      situate(id.append(node.step), argq, successor)
    end

    private def situate(id : NodeId, argq : Deque(SituatedNode), node : AutomatonIdStep) : Slice(SituatedNode)
      assert successor = node.successor.as?(NodeInstance)
      situate(NodeId.new(id.automaton + node.step, Rack::NodeAddr.empty), argq, successor)
    end

    def situate(instantiated_roots : Slice(NodeInstance)) : Slice(SituatedNode)
      situated = Pf::Kit.stack_array(SituatedNode)
      instantiated_roots.each do |root|
        argq = Deque(SituatedNode).new
        situated.concat(situate(NodeId.empty, argq, root))
      end

      situated.to_unsafe_readonly_slice!
    end

    defrecord StagingWindow, id : NodeId, key : Slice(Term), spec : WindowSpec, scenery : Term

    def render(microfold : Microfold::Codex, node : SituatedLeaf) : {Slice(StagingWindow), Term::Rep}
      # Fast path
      if node.questions.empty?
        return Slice(StagingWindow).empty, Term.rep(node.original)
      end

      # (p "Hello World" ?w: _)
      assert dict = node.original.as_d?

      # Replace question pair values with path so that we can reference back
      # from Scenery::Scene.
      dict = dict.transaction do |commit|
        idQ = NodeId.quote(node.id)
        node.questions.each do |question|
          commit.with(question.name, idQ)
        end
      end

      {Slice(StagingWindow).empty, Term.rep_of(dict)}
    end

    def render(microfold : Microfold::Codex, node : SituatedMousearea) : {Slice(StagingWindow), Term::Rep}
      hitarea = Term.of(:hitarea, {NodeId.quote(node.id), MxRack::Mousearea::Opacity.quote(node.opacity)})
      {Slice(StagingWindow).empty, Term.rep(hitarea)}
    end

    private def render_grouplike(id : NodeId, head : Term, children : Slice(SituatedNode), questions : Slice(Question), pairspart : Term::Dict, &) : {Slice(StagingWindow), Term}
      windows = Pf::Kit.stack_array(StagingWindow, 8)

      markup = pairspart.transaction do |commit|
        # Replace question pair values with path so that we can reference back
        # from Scenery::Scene.
        idQ = NodeId.quote(id)
        questions.each do |question|
          commit.with(question.name, idQ)
        end

        commit << head
        children.each do |child|
          subwindows, rep = yield child
          windows.concat(subwindows)
          commit.concat(rep)
        end
      end

      {windows.to_unsafe_readonly_slice!, Term.of(markup)}
    end

    def render(microfold : Microfold::Codex, node : SituatedGroup) : {Slice(StagingWindow), Term::Rep}
      windows, markup = render_grouplike(node.id, node.head, node.children, node.questions, node.pairspart) { |child| render(microfold, child) }
      {windows, Term.rep(markup)}
    end

    def render(microfold : Microfold::Codex, node : SituatedWindow) : {Slice(StagingWindow), Term::Rep}
      head = Term.of(:window)
      windows, markup = render_grouplike(node.id, head, node.children, node.questions, node.pairspart) { |child| render(microfold, child) }

      # Render the resulting Microfold markup to get Scenery. Only after we have Scenery
      # can we try parsing the window spec. This is because of paris such as `backdrop: _`,
      # which can be set on the window by Microfold (e.g. `backdrop-black`), and which we
      # must later read in window_spec().
      scenery = Microfold.pooled_render(microfold, markup).unwrap

      # When a spec is invalid, this invalidates all nested subwindows. Because they
      # conceptually belong to the parent window, and the parent window's spec
      # is malformed, so it isn't a window at all . . .
      unless spec = MxRack.window_spec?(scenery)
        return {Slice(StagingWindow).empty, Term.rep}
      end

      resulting_windows = Pf::Kit.stack_array(StagingWindow, 8)

      windows.each do |window|
        resulting_window = StagingWindow.new(window.id, window.key.prepend(node.key), window.spec, window.scenery)
        resulting_windows << resulting_window
      end

      resulting_window = StagingWindow.new(node.id, Slice[spec.key], spec, scenery)
      resulting_windows << resulting_window

      {resulting_windows.to_unsafe_readonly_slice!, Term.rep}
    end

    def render(microfold : Microfold::Codex, situated_roots : Slice(SituatedNode)) : Slice(StagingWindow)
      windows = Pf::Kit.stack_array(StagingWindow, 8)

      situated_roots.each do |root|
        subwindows, _ = render(microfold, root)
        windows.concat(subwindows)
      end

      windows.to_unsafe_readonly_slice!
    end

    def widgets(node : SituatedLeaf) : Term::Rep
      # Fast path
      if node.questions.empty?
        return Term.rep(node.original)
      end

      # E.g. (p "Hello World" ?w: _)

      assert dict = node.original.as_d?

      # Replace question pair values with path so that we can reference back
      # from Scenery::Scene.
      dict = dict.transaction do |commit|
        idQ = NodeId.quote(node.id)
        node.questions.each do |question|
          commit.with(question.name, idQ)
        end
      end

      Term.rep_of(dict)
    end

    def widgets(node : SituatedMousearea) : Term::Rep
      hitarea = Term.of(:hitarea, {NodeId.quote(node.id), MxRack::Mousearea::Opacity.quote(node.opacity)})
      Term.rep(hitarea)
    end

    def widgets(node : SituatedGroup) : Term::Rep
      repr = node.pairspart.transaction do |commit|
        # Replace question pair values with path so that we can reference back
        # from Scenery::Scene.
        idQ = NodeId.quote(node.id)
        node.questions.each do |question|
          commit.with(question.name, idQ)
        end

        commit << node.head
        node.children.each do |child|
          commit.concat(widgets(child))
        end
      end

      Term.rep_of(repr)
    end

    def widgets(node : SituatedWindow) : Term::Rep
      Term.rep
    end

    def widgets(situated_roots : Slice(SituatedNode)) : Term::Rep
      Term.flatten(situated_roots) { |root| widgets(root) }
    end
  end

  def windows(cache : Visualize::DistillCache, microfold : Microfold::Codex, id : NodeId, root : Rack::Root) : Slice(GlobalWindow)
    components = Visualize.components(root)

    ctx = Visualize::DistillContext.new(cache, microfold)
    distilled_roots = Visualize.distill(ctx, components, root).map do |root|
      Visualize::AutomatonIdStep.wrap(id.automaton, Visualize::AddrStep.wrap(id.addr, root))
    end

    hg = Rack::Hypergraph.new(root)
    instance_roots = Visualize.instantiate(hg, distilled_roots)
    situated_roots = Visualize.situate(instance_roots)
    staging_windows = Visualize.render(microfold, situated_roots)

    if staging_windows.size > 1
      window_keys = staging_windows.to_bag(&.key)
    end

    staging_windows.to_compact_readonly_slice do |staging_window|
      # Keys collide! Suppress all colliding windows.
      next unless window_keys.nil? || window_keys.count(staging_window.key) == 1

      GlobalWindow.new(Term.of(staging_window.key), staging_window.spec, staging_window.scenery)
    end
  end

  def visualize(cache : Visualize::DistillCache, microfold : Microfold::Codex, recognizer : Rack::Recognizer, world : Term) : Slice(GlobalWindow)
    root = recognizer.recognize_world(world)
    if root.is_a?(Rack::Inert) # E.g. *world* is `42`.
      return Slice(GlobalWindow).empty
    end

    id = NodeId.empty
    windows(cache, microfold, id, root)
  end
end

# handle

module Ww::MxRack
  # :nodoc:
  defrecord HandleContext,
    hg : Rack::Hypergraph,
    container : Rack::IParent,
    addr : Rack::NodeAddr,
    submit : Rack::NodeAddr, Term ->

  def handle(ctx : HandleContext, spec : WindowSpec, message : WindowHoverChanged) : Nil
    if spec.flags.wants_hover?
      ctx.submit.call(ctx.addr, Term.morph(ctx.container.original, {:hover, message.hover}))
    end

    if message.hover == false # Mouse moved out of window, not dragging
      # Unset `l: _` and `t: _` on `position: always` and `position: drag` mice. We don't do
      # this for `position: never` mice because we don't control their `l: _`, `t: _`.
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mouse::PositionAlways) do |mouse, addr|
        ctx.submit.call(addr, Term.morph(mouse.original, {:l, nil}, {:t, nil}))
      end
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mouse::PositionDrag) do |mouse, addr|
        ctx.submit.call(addr, Term.morph(mouse.original, {:l, nil}, {:t, nil}))
      end

      # Clear `mousearea` nodes when window loses all mice.
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mousearea::WithMice) do |mousearea, addr|
        ctx.submit.call(addr, Term.of(mousearea.original.replace(1u32...mousearea.original.uitemsize, Term.rep)))
      end
    end
  end

  def handle(ctx : HandleContext, spec : WindowSpec, message : WindowFocusChanged) : Nil
    if spec.flags.wants_focus?
      ctx.submit.call(ctx.addr, Term.morph(ctx.container.original, {:focus, message.focus}))
    end
  end

  def handle(ctx : HandleContext, spec : WindowSpec, message : WindowFormChanged) : Nil
    if spec.flags.wants_form?
      ctx.submit.call(ctx.addr, Term.morph(ctx.container.original, {:form, MxRack.transcribe(message.form)}))
    end
  end

  def handle(ctx : HandleContext, spec : WindowSpec, message : WindowSizeChanged) : Nil
    return unless spec.flags.wants_size?

    ctx.submit.call(ctx.addr,
      Term.morph(ctx.container.original,
        {:width, message.width},
        {:height, message.height},
      ),
    )
  end

  def handle(ctx : HandleContext, message : MouseMoved) : Nil
    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mouse::PositionAlways) do |mouse, addr|
      next unless mouse.accepts?(message.mouse_id)

      ctx.submit.call(addr,
        Term.morph(mouse.original,
          {:l, message.x},
          {:t, message.y},
        ),
      )
    end

    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mousearea::PositionAlwaysWithMice) do |mousearea, addr|
      next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }

      ctx.submit.call(addr,
        Term.morph(mousearea.original,
          {mouse.index, :l, message.x},
          {mouse.index, :t, message.y},
        ),
      )
    end
  end

  def handle(ctx : HandleContext, message : MouseDragged) : Nil
    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mouse::PositionDrag) do |mouse, addr|
      next unless mouse.accepts?(message.mouse_id)

      ctx.submit.call(addr,
        Term.morph(mouse.original,
          {:l, message.x},
          {:t, message.y},
        ),
      )
    end

    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mousearea::PositionDragWithMice) do |mousearea, addr|
      next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }
      # Let Automaton#reflect() machinery define dl: _ and dt: _ first. Only then should we
      # stream l: _ and t: _.
      next unless model = mousearea.original[mouse.index]?.as_d?
      next unless model.includes?(:dl) && model.includes?(:dt)

      ctx.submit.call(addr,
        Term.morph(mousearea.original,
          {mouse.index, :l, message.x},
          {mouse.index, :t, message.y},
        ),
      )
    end
  end

  def handle(ctx : HandleContext, message : MouseButtonPressed) : Nil
    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mouse) do |mouse, addr|
      next unless mouse.accepts?(message.mouse_id)

      ctx.submit.call(addr, Term.morph(mouse.original, {message.button, message.clicks}))
    end

    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mousearea::WithMice) do |mousearea, addr|
      next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }

      ctx.submit.call(addr, Term.morph(mousearea.original, {mouse.index, message.button, message.clicks}))
    end
  end

  def handle(ctx : HandleContext, message : MouseButtonReleased) : Nil
    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mouse) do |mouse, addr|
      next unless mouse.accepts?(message.mouse_id)

      repr = mouse.original.without(message.button)

      pass do
        next unless mouse.is_a?(Mouse::PositionDrag)
        next if Mouse.pressed?(repr)

        # Clear drag l, t when all mouse buttons are released.
        repr = repr.without(:l).without(:t)
      end

      ctx.submit.call(addr, Term.of(repr))
    end

    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Mousearea::WithMice) do |mousearea, addr|
      next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }
      next unless repr = mousearea.original[mouse.index]?.as_d?

      repr = repr.without(message.button)

      pass do
        next if Mouse.pressed?(repr)
        next unless mousearea.is_a?(Mousearea::PositionDrag)

        # Clear drag l, t when all mouse buttons are released.
        repr = repr.without(:l).without(:t)
      end

      ctx.submit.call(addr, Term.morph(mousearea.original, {mouse.index, repr}))
    end
  end

  def handle(ctx : HandleContext, message : KeyPressed | RunePressed) : Nil
    case message
    in KeyPressed  then repr = message.key
    in RunePressed then repr = message.rune
    end

    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Input::KeyReceiver) do |input, addr|
      next if message.is_a?(KeyPressed) && input.runic?
      next if message.is_a?(RunePressed) && !input.runic?

      original = input.original
      # [input keys_*]  [keyboard keys_*]
      keys = original.items.move(1)

      index = keys.bsearch_index { |candidate| Term.compare(candidate.itemspart, repr.itemspart) >= 0 }
      if index.nil?
        ctx.submit.call(addr, Term.of(original.append(repr)))
        next
      end

      pred = keys[index]
      next if pred == repr # Unchanged

      index += 1 # Adjust for move(1) above.

      # Replace key with updated.
      if pred.itemspart == repr.itemspart
        ctx.submit.call(addr, Term.of(original.with(index, repr)))
        next
      end

      # Insert key.
      ctx.submit.call(addr, Term.of(original.replace(index...index, Term.rep(repr))))
    end
  end

  def handle(ctx : HandleContext, message : KeyReleased | RuneReleased) : Nil
    case message
    in KeyReleased  then repr = message.key
    in RuneReleased then repr = message.rune
    end

    WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.container, Input::KeyReceiver) do |input, addr|
      next if message.is_a?(KeyReleased) && input.runic?
      next if message.is_a?(RuneReleased) && !input.runic?

      original = input.original
      # [input keys_*]  [keyboard keys_*]
      keys = original.items.move(1)

      unless index = keys.index { |candidate| candidate.itemspart == repr.itemspart }
        next # unchanged
      end

      index += 1 # Adjust for move(1) above.
      ctx.submit.call(addr, Term.of(original.replace(index...index + 1, Term.rep)))
    end
  end

  private def focus_transfer!(schedule, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : WindowGroup) : Nil
    wanted = false
    WindowGroup.each_subordinate(hg, addr, node, Input::Wanted) do
      wanted = true
    end

    return unless wanted

    seized = false
    WindowGroup.each_subordinate(hg, addr, node, Input::Seized) do
      seized = true
    end

    if seized
      WindowGroup.each_subordinate(hg, addr, node, Input::Wanted) do |input, input_addr|
        schedule[input_addr] = Term.morph(input.original, {:focus, nil})
      end
      WindowGroup.each_subordinate(hg, addr, node, Input::Active) do |input, input_addr|
        schedule[input_addr] = Term.morph(input.original, {:focus, nil})
      end
    else
      WindowGroup.each_subordinate(hg, addr, node, Input::Wanted) do |input, input_addr|
        schedule[input_addr] = Term.morph(input.original, {:focus, true})
      end
      WindowGroup.each_subordinate(hg, addr, node, Input::Active) do |input, input_addr|
        schedule[input_addr] = Term.morph(input.original, {:focus, nil})
      end
    end
  end

  private def focus_transfer!(schedule, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node) : Nil
    case node
    in Rack::IInert, Rack::IGnd
    in Rack::Mixture, Rack::Scope
      focus_transfer!(schedule, hg, addr, node.successor)
    in Rack::IParent
      summary = Rack.summarize(node)
      return node.original unless summary.includes?(Input)

      node.fanout.each_node_with_key do |child, key|
        focus_transfer!(schedule, hg, addr.append(key), child)
      end
    in Rack::Guard
      summary = Rack.summarize(node)
      return node.original unless summary.includes?(Input)
      return node.original unless node.passable?(hg, addr)

      focus_transfer!(schedule, hg, addr, node.successor)
    end
  end

  # Performs focus transfer on *world*.
  #
  # Focus transfer converts focus: wanted -> focus: true, focus: true -> (focus): ();
  # if there's a focus: seized input in the window, focus: wanted -> (focus): (),
  # focus: true -> (focus): ().
  def focus_transfer(recognizer : Recognizer, world : Term) : Term
    root = recognizer.recognize_world(world)
    if root.is_a?(Rack::Inert)
      return world
    end

    hg = Rack::Hypergraph.new(root)
    addr = Rack::NodeAddr.empty
    schedule = Rack::NodeAddrRouter::Builder(Term).new
    focus_transfer!(schedule, hg, addr, root)

    Rack.apply(root, schedule.router)
  end

  # Requests focus for the previous focusable input in a window *node* at *addr*,
  # or for the last one. Calls *submit* for each modified node.
  #
  # This is normally called when you press the Tab key.
  def focus_prev(hg : Rack::Hypergraph, addr waddr : Rack::NodeAddr, node wnode : Rack::IParent, &submit : Rack::NodeAddr, Term ->) : Nil
    inputs = Pf::Kit.stack_array({Input::Focusable, Rack::NodeAddr})
    WindowGroup.each_subordinate(hg, waddr, wnode, Input::Focusable) do |input, addr|
      inputs << {input, addr}
    end

    return if inputs.empty?

    # Focus last input if none are active.
    if inputs.none? { |input, _| input.is_a?(Input::Active) }
      input, addr = inputs.last

      proposal = input.original.with(:focus, :wanted)
      submit.call(addr, Term.of(proposal))
      return
    end

    # _ inactive active -> wanted
    # inactive active _ -> inactive
    inputs.each_with_index do |(input, addr), index|
      if input.is_a?(Input::Inactive)
        succ, _ = inputs[(index + 1) % inputs.size]
        next unless succ.is_a?(Input::Active)

        proposal = input.original.with(:focus, :wanted)
        submit.call(addr, Term.of(proposal))
        next
      end

      if input.is_a?(Input::Active)
        pred, _ = inputs[(index - 1) % inputs.size]
        next unless pred.is_a?(Input::Inactive)

        proposal = input.original
          .without(:focus)
          .replace(1u32...input.original.uitemsize, Term.rep)
        submit.call(addr, Term.of(proposal))
        next
      end
    end
  end

  # Requests focus for the next focusable input in a window *node* at *addr*,
  # or for the first one. Calls *submit* for each modified node.
  #
  # This is normally called when you press the Tab key.
  def focus_next(hg : Rack::Hypergraph, addr waddr : Rack::NodeAddr, node wnode : Rack::IParent, &submit : Rack::NodeAddr, Term ->) : Nil
    inputs = Pf::Kit.stack_array({Input::Focusable, Rack::NodeAddr})
    WindowGroup.each_subordinate(hg, waddr, wnode, Input::Focusable) do |input, addr|
      inputs << {input, addr}
    end

    return if inputs.empty?

    # Focus first input if none are active.
    if inputs.none? { |input, _| input.is_a?(Input::Active) }
      input, addr = inputs.first

      proposal = input.original.with(:focus, :wanted)
      submit.call(addr, Term.of(proposal))
      return
    end

    # active inactive _ -> wanted
    # _ active inactive -> inactive
    inputs.each_with_index do |(input, addr), index|
      if input.is_a?(Input::Inactive)
        pred, _ = inputs[(index - 1) % inputs.size]
        next unless pred.is_a?(Input::Active)

        proposal = input.original.with(:focus, :wanted)
        submit.call(addr, Term.of(proposal))
        next
      end

      if input.is_a?(Input::Active)
        succ, _ = inputs[(index + 1) % inputs.size]
        next unless succ.is_a?(Input::Inactive)

        proposal = input.original
          .without(:focus)
          .replace(1u32...input.original.uitemsize, Term.rep)
        submit.call(addr, Term.of(proposal))
        next
      end
    end
  end

  # Clears focus of all active inputs in a window *node* at *addr*. Calls *submit*
  # for each modified node.
  #
  # This is normally called when you press the Escape key.
  def focus_escape(hg : Rack::Hypergraph, addr waddr : Rack::NodeAddr, node wnode : Rack::IParent, &submit : Rack::NodeAddr, Term ->) : Nil
    WindowGroup.each_subordinate(hg, waddr, wnode, Input::Active) do |input, addr|
      proposal = input.original
        .without(:focus)
        .replace(1u32...input.original.uitemsize, Term.rep)
      submit.call(addr, Term.of(proposal))
    end
  end
end

# answers

module Ww::MxRack
  defrecord Answer, receiver : NodeId, key : Term, value : Term

  private def reply?(node : Scenery::ZStack, box : Scenery::Box, vbox : Scenery::VBox, question : Term) : Term?
    # |@ mxrack.[visual question]
    #
    # |@summary
    # Appearance questions supported by visual nodes (of the type, e.g., "What is your width?").
    #
    # |@block
    # Visual nodes can respond to a variety of so-called *visual questions*. You
    # ask these questions in the pairspart of the visual node of interest, and
    # the node keeps answering them, live, as the application evolves.
    #
    # The keys of all visual questions start with `?`. The corresponding values
    # can be anything at all; they will be overwritten by the answer on
    # the next frame.
    #
    # By convention, we seed questions with `_` (the underscore symbol); although
    # if you for some reason do not like that, you can use any other symbol or term.
    # On the next tick, if possible, the seed gets replaced by the node's answer,
    # which is going to be updated by the node from that point onwards.
    #
    # |@example
    # ```wwml
    # ;; Frame 0 (seed)
    #
    # (window width: 500 height: 400
    #   (p "Hello World" ?w: _ ?h: _))
    #
    # ;; Frame 1
    #
    # (window width: 500 height: 400
    #   (p "Hello World" ?w: ≈500 ?h: ≈400))
    # ```
    #
    # In this example, we are asking the `p` about its width (`?w: _`) and height
    # (`?h: _`). In the second frame the `p` answers with `500x400`, which is
    # the same as the size of the window (which the `p` "floods").
    case question
    when Term.of(:"?w")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?w: _}
      #
      # |@block
      # Replaces the value of `?w` with the *logical* width of the visual node.
      # *Logical* sizes are not affected by overflow and transforms.
      Term.of(box.bounds.w)
    when Term.of(:"?h")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?h: _}
      #
      # |@block
      # Replaces the value of `?h` with the *logical* height of the visual node.
      # *Logical* sizes are not affected by overflow and transforms.
      Term.of(box.bounds.h)
    when Term.of(:"?l")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?l: _}
      #
      # |@block
      # Replaces the value of `?l` with the absolute (window-space) left position
      # of the visual node.
      Term.of(box.bounds.x)
    when Term.of(:"?r")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?r: _}
      #
      # |@block
      # Replaces the value of `?r` with the absolute (window-space) right position
      # of the visual node.
      Term.of(box.bounds.x + box.bounds.w)
    when Term.of(:"?t")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?t: _}
      #
      # |@block
      # Replaces the value of `?t` with the absolute (window-space) top position
      # of the visual node.
      Term.of(box.bounds.y)
    when Term.of(:"?b")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?b: _}
      #
      # |@block
      # Replaces the value of `?b` with the absolute (window-space) bottom position
      # of the visual node.
      Term.of(box.bounds.y + box.bounds.h)
    when Term.of(:"?visual-w")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?visual-w: _}
      #
      # |@block
      # Replaces the value of `?visual-w` with the *visual* width of the node. Visual
      # sizes are affected by overflow and transforms.
      Term.of(vbox.bounds.w)
    when Term.of(:"?visual-h")
      # |@ mxrack.[visual question]
      #
      # |@pattern
      # {¦ ?visual-h: _}
      #
      # |@block
      # Replaces the value of `?visual-h` with the *visual* height of the node. Visual
      # sizes are affected by overflow and transforms.
      Term.of(vbox.bounds.h)
    when Term.of(:"?aim-x")
      return unless clip = Scenery.first?(node, box, Scenery::Clip(Scenery::AimedNode))
      return unless rect = clip.aim_rect

      Term.of(rect.x)
    when Term.of(:"?aim-y")
      return unless clip = Scenery.first?(node, box, Scenery::Clip(Scenery::AimedNode))
      return unless rect = clip.aim_rect

      Term.of(rect.y)
    when Term.of(:"?aim-offset-x")
      return unless clip = Scenery.first?(node, box, Scenery::Clip(Scenery::AimedNode))

      Term.of(clip.aim.x)
    when Term.of(:"?aim-offset-y")
      return unless clip = Scenery.first?(node, box, Scenery::Clip(Scenery::AimedNode))

      Term.of(clip.aim.y)
    when Term.of(:"?navs")
      Term.of(Textoscope.navs(node, box))
    when Term.of(:"?nav")
      navs = Textoscope.navs(node, box)
      navs.single?
    end
  end

  # Leaves
  private def answers(
    node : Scenery::Inert | Scenery::RectShape | Scenery::HitArea | Scenery::Pending | Scenery::Img | Scenery::Svg | Scenery::IconGlyph | Scenery::ShapedText,
    box : Scenery::Box,
    vbox : Scenery::VBox,
  ) : Slice(Answer)
    Slice(Answer).empty
  end

  private def answers(node : Scenery::ZStack, box : Scenery::Box, vbox : Scenery::VBox) : Slice(Answer)
    unless info = node.info
      return answers(node.children, box, vbox)
    end

    if info.pairs.empty? # Fast path
      return answers(node.children, box, vbox)
    end

    answers = Pf::Kit.stack_array(Answer)

    info.pairs.each_entry do |key, value|
      next unless keysym = key.as_sym?
      next unless keysym.prefixed_by?('?')
      next unless receiver = NodeId.unquote?(value)

      answer = reply?(node, box, vbox, key) || Term.of(:_)
      answers << Answer.new(receiver, key, answer)
    end

    # Inline answers(node.children, box) to reuse the existing `answers` stack array.
    node.children.zip(box.children, vbox.children) do |child, child_box, child_vbox|
      child_box = child_box.translate(box.bounds.tl)
      child_vbox = Scenery::VBox.new(child_vbox.bounds.translate(vbox.bounds.tl), child_vbox.children)
      answers.concat(answers(child, child_box, child_vbox))
    end

    answers.to_unsafe_readonly_slice!
  end

  # Parents
  private def answers(
    node : Scenery::Vantage | Scenery::Padding | Scenery::Align | Scenery::XYStack | Scenery::Composite | Scenery::TransformMatrix | Scenery::Clip | Scenery::Gate,
    box : Scenery::Box,
    vbox : Scenery::VBox,
  ) : Slice(Answer)
    answers(node.children, box, vbox)
  end

  private def answers(nodes : Slice(Scenery::AimedNode), box : Scenery::Box, vbox : Scenery::VBox) : Slice(Answer)
    answers = Pf::Kit.stack_array(Answer)

    nodes.zip(box.children, vbox.children) do |node, node_box, node_vbox|
      node_box = node_box.translate(box.bounds.tl)
      node_vbox = Scenery::VBox.new(node_vbox.bounds.translate(vbox.bounds.tl), node_vbox.children)
      answers.concat(answers(node, node_box, node_vbox))
    end

    answers.to_unsafe_readonly_slice!
  end

  def answers(scene : Scenery::Scene) : Slice(Answer)
    # Convert OriginBox -> Box.
    box = scene.box.translate(Scenery::Point[0, 0])
    answers(scene.root.node, box, scene.vbox)
  end
end

# run

module Ww::MxRack
  defrecord ArgConf, flags : ArgFlags, seed_path : NormalPath

  @[::Flags]
  enum ArgFlags
    Quiet
    Probe
    Stat
    Live
    SingleStep
  end

  private def boot(signal : BlockingSignal, eventq : EventQueue) : MediaProgramQueue
    wg = WaitGroup.new(3) # SDL and two adapters

    mpq = SdlLoop.start(wg, signal, eventq)

    spawn(name: "[MxRack] PathService adapter") do
      PathService.listen(wg) { eventq << ResourceChanged.new }
    end

    spawn(name: "[MxRack] HTTPService adapter") do
      HTTPService.listen(wg) { eventq << ResourceChanged.new }
    end

    # Wait until everything initializes.
    wg.wait

    mpq
  end

  private def watch(outp : IO, argconf : ArgConf) : Nil
    seed_path = argconf.seed_path

    # Watch seed.
    if argconf.flags.live?
      PathMonitorService.add(seed_path.parent)
      Console.display(outp, Console::InfoLog.new("Watching #{seed_path.parent} for changes to #{seed_path.basename}"))

      PathMonitorService.add(NormalPath["runtime/codices"])
      Console.display(outp, Console::InfoLog.new("Watching runtime/codices for changes to codices"))
    end
  end

  # A low-level programmatic entry point to MxRack.
  def run(outp : IO, signal : BlockingSignal, eventq : EventQueue, argconf : ArgConf, argv : Term::Dict) : Nil
    Console.display(outp, Console::MxBanner.new)

    # NOTE: *mpq* is short for *media program queue*.
    mpq = boot(signal, eventq)
    wm = WindowManager.new(mpq)
    Console.display(outp, Console::InfoLog.new("Initialized adapters & SDL"))

    watch(outp, argconf)

    machine = Machine.new(outp, signal, eventq, argconf, argv, mpq, wm)
    machine.run

    Console.display(outp, Console::InfoLog.new("Circuit reached quiescence"))

    # TODO: teardown
  end

  # :nodoc:
  HELP = <<-'HELP'
  USAGE
    mxrack [OPTIONS] path/to/seed.wwml
    mxrack [OPTIONS] path/to/seed.wwml -- [CIRCUIT ARGS]

  SYNOPSIS
    Media Extensions for Rack. MxRack lets you build interactive applications
    with Wirewright.

  OPTIONS
    --quiet
      Suppress circuit printout before each frame.
    --probe
      Print probes (`rack.probe`), on change, instead of the entire circuit. This
      is useful for debugging large circuits if you don't have access to or
      don't want to use MuSoma. Instead of flooding your terminal with massive
      frame dumps, wrap nodes in the circuit with `rack.probe`, and trace only
      their evolution.
    --stat
      Print statistics for each frame.
    --live
      EXPERIMENTAL: Watch for changes to the seed source and attempt to merge them.
      Failed merges prompt full reload.
      Please note that in some circumstances you will have to do a full reload,
      because not all changes derived from WwML source code can be sanely merged
      into a running circuit. On the other hand, the best way to live-edit
      circuits is essentially to do what MuSoma does: to have an editor inside it
      and command/"drive" it remotely.
    --single-step
      Wait for input from the terminal after every frame.

  CIRCUIT ARGS
    Circuit arguments are passed to the circuit. They can be accessed through
    the `mxrack.argv` node.

  EXAMPLE
    $ echo '(window (p "Kaixo mundua!"))' > /tmp/seed.wwml
    $ mxrack /tmp/seed.wwml

  HELP

  # A high-level programmatic entry point to MxRack.
  def run(outp : IO, signal : BlockingSignal, eventq : EventQueue, args : Array(String)) : Nil
    if argsep = args.index { |arg| arg == "--" }
      args_conf = args[...argsep]
      argv = Term[args[argsep + 1..]]
    else
      args_conf = args.dup
      argv = Term[]
    end

    flags = ArgFlags::None
    flags |= ArgFlags::Quiet if args_conf.delete("--quiet")
    flags |= ArgFlags::Probe if args_conf.delete("--probe")
    flags |= ArgFlags::Stat if args_conf.delete("--stat")
    flags |= ArgFlags::Live if args_conf.delete("--live")
    flags |= ArgFlags::SingleStep if args_conf.delete("--single-step")

    unless seed_filename = args_conf.shift?
      outp << HELP
      return
    end

    seed_path = NormalPath[seed_filename]

    run(outp, signal, eventq, ArgConf.new(flags, seed_path), argv)
  end

  # Entry point to MxRack.
  def run : Nil
    ctx = Fiber::ExecutionContext::Isolated.new("MxRack main thread", spawn_context: MT) do
      signal = BlockingSignal.new
      events = EventQueue.new(signal)
      run(STDOUT, signal, events, ARGV)
    end
    ctx.wait
  end
end

# misc

module Ww::MxRack
  private def themes!(sink : Pf::Kit::HybridArray, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node) : Nil
    if node.is_a?(ThemeMixin)
      sink << node.contribution
      return
    end

    case node
    in Rack::IInert, Rack::IGnd
    in Rack::Mixture, Rack::Scope
      themes!(sink, hg, addr, node.successor)
    in Rack::IParent
      summary = Rack.summarize(node)
      return unless summary.includes?(ThemeMixin)

      node.fanout.each_node_with_key do |child, key|
        themes!(sink, hg, addr.append(key), child)
      end
    in Rack::Guard
      summary = Rack.summarize(node)
      return unless summary.includes?(ThemeMixin)
      return unless node.passable?(hg, addr)

      themes!(sink, hg, addr, node.successor)
    end
  end

  def themes(recognizer : Recognizer, *worlds : Term) : Slice(Term::Dict)
    sink = Pf::Kit.stack_array(Term::Dict)

    worlds.each do |world|
      circuit = recognizer.recognize_world(world)
      next if circuit.is_a?(Rack::Inert)

      hg = Rack::Hypergraph.new(circuit)
      addr = Rack::NodeAddr.empty
      themes!(sink, hg, addr, circuit)
    end

    sink.to_unsafe_readonly_slice!
  end
end

# repr

module Ww::MxRack
  class ReprGnd
    include Rack::IGnd

    getter original : Term

    def initialize(@original)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigReprGnd
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

  struct ReprRecognizer < Rack::Recognizer
    getter token : Term::Num

    def initialize(@token)
      super()
    end

    def recognize!(original : Term) : Rack::Node
      node = MxRack.recognize!(self, original)
      if node.is_a?(Rack::IInert)
        return node
      end

      Term.case(original) do
        matchpi(
          %{(rule _ _ ⍊ -open)},
          %{(slot _ _? ⍊ -open)},
          %{(device _* ⍊ -open)},
          %{[rewriter _*]},
          %{(section _string _* ⍊ -open)},
          %{(supervisor (@_ @_ _ - @_) _* ⍊ -open)},
        ) do
          continue if MxRack.editing?(original, @token)

          ReprGnd.new(node.original)
        end

        # It's unconditionally a parent node for MuSoma. For Rack, on the other
        # hand, it's a ground node.
        matchpi(
          %{[slot _ _]},
          %{[node _ _]},
          %{(section _string _* ⍊ open)},
          %{(rule _ _ ⍊ open)},
          %{(component _dict _*)},
          %{[server [@_ _ _?] _*]},
          %{[supervisor (@_ @_ _ - @_) _*]},
        ) do
          childrenQ = original.items.move(2)
          children = childrenQ.to_readonly_slice { |childQ| recognize(childQ) }
          range = 2u32...original.uitemsize
          Rack::Group.new(original.as_d, Rack::NodeFanout.new(children, range))
        end

        otherwise do
          node
        end
      end
    end
  end

  def editor?(term : Term, token : Term::Num) : Bool
    return false unless dict = term.as_d?
    return false unless dict.itemsonly? && dict.itemsize == 2

    head, _ = dict
    return false unless head == SYM_IBEAM

    _, candidate = dict
    candidate == token
  end

  # :nodoc:
  SYM_IBEAM = Term[:I]

  # :nodoc:
  SYM_EDITOR_SUMMARY = Term::Dict::Summary.of(Term.of(SYM_IBEAM))

  # Returns `true` if there is at least one editor in *world*. This function inspects
  # *world* itself, its entries if it is a dict and so on, recursively.
  def editing?(world : Term, token : Term::Num, limit : UInt32 = UInt32::MAX) : Bool
    if limit.zero?
      return false # not editing
    end

    unless dict = world.as_d?
      return false # not editing
    end

    unless dict.probably_includes?(SYM_IBEAM)
      return false # not editing
    end

    if editor?(world, token)
      return true # editing
    end

    # Use guided descent to speed up search.
    dict.each_entry(SYM_EDITOR_SUMMARY) do |_, value|
      if editing?(value, token, limit - 1)
        return true # editing
      end
    end

    false # not editing
  end

  defrecord ReprContext,
    distill : Visualize::DistillContext,
    components : Visualize::ComponentArray,
    hg : Rack::Hypergraph,
    token : Term::Num

  def repr(ctx : ReprContext, id : NodeId, node : Rack::IInert) : Term
    Term.of(:inert, node.original)
  end

  def repr(ctx : ReprContext, id : NodeId, node : Rack::IGnd) : Term
    Term.of(:gnd, node.original, addr: id.addr)
  end

  def repr(ctx : ReprContext, id : NodeId, node : Rack::Mixture) : Term
    Term.of(:inert, node.original)
  end

  def repr(ctx : ReprContext, id : NodeId, node : Rack::Scope) : Term
    repr(ctx, id, node.successor)
  end

  def term_follow?(node : Rack::ICircuit, addr : Rack::NodeAddr) : Rack::Node?
    addr.each do |step|
      loop do
        case node
        in Rack::IInert, Rack::IGnd, Rack::Mixture
          return
        in Rack::Scope, Rack::Guard
          node = node.successor
          next
        in Rack::IParent
          node = node.fanout[step]? || return
          break
        end
      end
    end

    node
  end

  def repr(ctx : ReprContext, id : NodeId, node : Rack::IParent) : Term
    # If there is a passable path to this `widget` node, we visualize it. If there is
    # no such path (e.g. widget is inside a supervisor template), we simply render
    # the `widget` as a parent.
    pass do
      next unless node.is_a?(Widget)
      next if editing?(node.original, ctx.token)
      next unless widget = term_follow?(ctx.hg.root, id.addr)
      next unless widget.is_a?(Widget)

      distilled_roots = Visualize.distill(ctx.distill, ctx.components, widget).to_readonly_slice do |root|
        Visualize::AutomatonIdStep.wrap(id.automaton, Visualize::AddrStep.wrap(id.addr, root))
      end

      instance_roots = Visualize.instantiate(ctx.hg, distilled_roots)
      situated_roots = Visualize.situate(instance_roots)
      visuals = Visualize.widgets(situated_roots)
      next if visuals.empty?

      markup = Term::Dict.build do |commit|
        commit << :group
        commit.concat(visuals)
      end

      scenery = Microfold.pooled_render(ctx.distill.microfold, Term.of(markup)).unwrap

      repr = Term::Dict.build do |commit|
        commit << :widget << scenery
        commit.with(:addr, id.addr)
      end

      return Term.of(repr)
    end

    repr = Term::Dict.build do |commit|
      commit << :parent
      commit.with(:addr, id.addr)
      commit.with(:reference, node.original)

      # Mark parents that contain the editor with editing: true.
      if editing?(node.original, ctx.token)
        commit.with(:editing, true)
      end

      node.original_dict.items.zip(0u32...node.original_dict.uitemsize) do |item, index|
        unless index.in?(node.fanout.begin...node.fanout.end)
          commit << {:inert, item}
          next
        end

        child = node.fanout[index - node.fanout.begin]
        commit << repr(ctx, id.append(index), child)
      end
    end

    Term.of(repr)
  end

  def repr(ctx : ReprContext, id : NodeId, node : Rack::Guard) : Term
    raise ArgumentError.new
  end

  def repr(auid : AutomatonId, recognizer : Rack::Recognizer, repr_recognizer : Rack::Recognizer, distill : Visualize::DistillContext, token : Term::Num, world : Term) : Term
    root = recognizer.recognize_world(world)
    repr_root = repr_recognizer.recognize_world(world)
    if root.is_a?(Rack::Inert) || repr_root.is_a?(Rack::Inert)
      return Term.of(:inert, world)
    end

    hg = Rack::Hypergraph.new(root)
    components = Visualize.components(root)
    ctx = ReprContext.new(distill, components, hg, token)

    repr = Term::Dict.build do |commit|
      commit << :root
      commit.with(:addr, Term[])
      commit.with(:reference, world.pairspart)
      commit.with(:token, token)

      # Mark parents that contain the editor with editing: true.
      if editing?(world, token)
        commit.with(:editing, true)
      end

      repr_root.fanout.each_with_index do |child, index|
        commit << repr(ctx, NodeId.new(auid, Rack::NodeAddr[index.to_u32]), child)
      end
    end

    Term.of(repr)
  end
end
