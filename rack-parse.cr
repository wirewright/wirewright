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
#   - automaton editor support (workspace token, workspace editing)
#   - how to disable nodes that have an editor with the given token in them?
#     In recognize()? As a post-edit of the tree after recognize_world()?
#   - automaton repr
#       - editing: _
#       - widget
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
#   This should make guided traversal -- essentially the only thing, along with
#   recognize() memoization, that is keeping us fast -- even smarter! We will take
#   a hit on small circuit performance, but on very large / poorly compartmentalized
#   circuits it's a definite advantage -- basically "forced optimal compartmentalization".
#
# - BUG: inputs don't see the cursor outside of text, which means selecting before first/
#   after last is impossible
#     this is more of an `?aim` problem and it's present in the "reigning" impl of MxRack too.

module ::Ww::MxRack
  extend self

  defrecord ArgConf, flags : ArgFlags, seed_path : NormalPath

  @[::Flags]
  enum ArgFlags
    Quiet
    Stat
    Live
  end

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
      case response = @promise.poll?
      in Nil # Not available yet
        Reused.new(@document)
      in Promise::Accepted(PathService::Reading)
        begin
          case reading = response.unwrap
          in PathService::ContentReading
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
          in PathService::DigestReading
            ReusedWithWarn.new(@document, "#{@entity} on disk is too large to load, running from memory")
          in PathService::Absent
            ReusedWithWarn.new(@document, "#{@entity} on disk lost or absent, running from memory")
          end
        ensure
          # Refresh promise.
          @promise = PathService.read(@path)
        end
      in Promise::Rejected
        # Refresh promise.
        @promise = PathService.read(@path)
        ReusedWithWarn.new(@document, "#{@entity} on disk lost or absent, running from memory")
      end
    end
  end

  # A simple wrapper around `Term` for ABA protection.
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

    # Calls *fn* with each *window*-owned node of type `T` and its address (i.e.,
    # doesn't descend into subwindows).
    def self.each_subordinate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, window : WindowGroup, cls : T.class, &fn : T, Rack::NodeAddr ->) : Nil forall T
      summary = Rack.summarize(window)
      return unless summary.includes?(T)

      window.fanout.each_node_with_key do |child, key|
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
      in Rack::IInert, Rack::IAutonomy, Rack::IGnd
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
    # getter focus : Focus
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

  # Representation of the `mxrack.automaton` node.
  class AutomatonLeaf
    include Rack::IGnd

    getter original_dict : Term::Dict
    getter key : Term
    getter workspace : Term::Dict
    getter draft : Rack::Root
    # WARNING: *present* may not correspond to `original` (this automaton node).
    # This only happens when *present* is equal to *draft*. This means you can't use
    # *present*'s `#original` -- for instance after rewriting -- to stand for automaton's
    # `original` node.
    getter present : Rack::Root

    def initialize(@original_dict, @key, @workspace, @draft, @present)
    end

    def self.signature : Rack::NodeSignature
      Rack::NodeSignature::SigAutomatonLeaf
    end

    def original : Term
      Term.of(@original_dict)
    end

    def merge_policy : Rack::MergePolicy
      Rack::MergeDiff.new(0u32)
    end

    def each_edge(& : Term ->) : Nil
    end
  end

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

      matchpi(<<-'WWML') do
      (mousearea _*
        ⍊ position_: (%optional never (%any never always drag))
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

      matchpiT %{[automaton (key_ workspace_dict) _*]} do
        draftQ = original.items.move(2)
        draft = draftQ.to_readonly_slice { |childQ| recognizer.recognize(childQ) }
        draft_range = 2u32...original.uitemsize
        draft_node = Rack::Root.new(original.as_d, Rack::NodeFanout.new(draft, draft_range))

        if presentQ = workspace[:present]?.as_d?
          present_range = 0u32...presentQ.uitemsize
          present_node = Rack::Root.new(presentQ,
            Rack::NodeFanout.new(
              presentQ.items.to_readonly_slice { |childQ| recognizer.recognize(childQ) },
              present_range,
            ),
          )
        else
          present_node = draft_node
        end

        AutomatonLeaf.new(original.as_d, key, workspace, draft_node, present_node)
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

    def_equals_and_hash to_slice
  end

  # Nodes can be identified within a *snapshot* of an MxRack circuit (but not across
  # snapshots -- there is no such way!) by keeping track of the id of the *automaton*
  # they're embedded in, and their *addr* within that automaton.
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
      io << '@'
      @automaton.join(io, '/')
      io << ':'
      @addr.join(io, '—')
    end
  end

  class Automaton
    defrecord WindowEvent, key : Term, message : WindowMessage | MouseMessage | KeyboardMessage

    def initialize(@id : AutomatonId, @signal : BlockingSignal, @recognizer : Rack::Recognizer)
      @ctx = Rack::Context.new(@signal)
      @pool = Rack::RulePool.new
      @queue = Deque(WindowEvent).new
    end

    def pending? : Bool
      @queue.present? || @ctx.pending?
    end

    def deadline? : Time::Instant?
      @ctx.deadline?
    end

    def enqueue(key : Term, message : WindowMessage | MouseMessage | KeyboardMessage) : Nil
      @queue << WindowEvent.new(key, message)
    end

    def window_query?(hg : Rack::Hypergraph, addr : Rack::NodeAddr, winquery : Indexable(Term), winpath : Slice(Term), node : Rack::Node) : {WindowGroup, Rack::NodeAddr}?
      if node.is_a?(WindowGroup)
        winpath = winpath.append(node.key)
        if winquery.equals?(winpath) { |l, r| l == r }
          return node, addr
        end
      end

      case node
      in Rack::IInert, Rack::IAutonomy, Rack::IGnd
      in Rack::Mixture, Rack::Scope
        window_query?(hg, addr, winquery, winpath, node.successor)
      in Rack::IParent
        summary = Rack.summarize(node)
        return unless summary.includes?(WindowGroup)

        node.fanout.each_node_with_key do |child, key|
          next unless needle = window_query?(hg, addr.append(key), winquery, winpath, child)
          return needle
        end
      in Rack::Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(WindowGroup)
        return unless node.passable?(hg, addr)

        window_query?(hg, addr, winquery, winpath, node.successor)
      end
    end

    defrecord ReceiveContext,
      hg : Rack::Hypergraph,
      spec : WindowSpec,
      scene : Scenery::Scene,
      node : WindowGroup,
      addr : Rack::NodeAddr,
      submit : Rack::NodeAddr, Term ->

    def receive!(ctx : ReceiveContext, message : WindowHoverChanged) : Nil
      if ctx.spec.flags.wants_hover?
        ctx.submit.call(ctx.addr, Term.morph(ctx.node.original, {:hover, message.hover}))
      end

      if message.hover == false # Mouse moved out of window, not dragging
        # Unset `l: _` and `t: _` on `position: always` and `position: drag` mice. We don't do
        # this for `position: never` mice because we don't control their `l: _`, `t: _`.
        WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mouse::PositionAlways) do |mouse, addr|
          ctx.submit.call(addr, Term.morph(mouse.original, {:l, nil}, {:t, nil}))
        end
        WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mouse::PositionDrag) do |mouse, addr|
          ctx.submit.call(addr, Term.morph(mouse.original, {:l, nil}, {:t, nil}))
        end

        # Clear `mousearea` nodes when window loses all mice.
        WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mousearea) do |mousearea, addr|
          ctx.submit.call(addr, Term.of(mousearea.original.replace(1u32...mousearea.original.uitemsize, Term.rep)))
        end
      end
    end

    def receive!(ctx : ReceiveContext, message : WindowFocusChanged) : Nil
      if ctx.spec.flags.wants_focus?
        ctx.submit.call(ctx.addr, Term.morph(ctx.node.original, {:focus, message.focus}))
      end
    end

    def receive!(ctx : ReceiveContext, message : WindowFormChanged) : Nil
      if ctx.spec.flags.wants_form?
        ctx.submit.call(ctx.addr, Term.morph(ctx.node.original, {:form, MxRack.transcribe(message.form)}))
      end
    end

    def receive!(ctx : ReceiveContext, message : WindowSizeChanged) : Nil
      return unless ctx.spec.flags.wants_size?

      ctx.submit.call(ctx.addr,
        Term.morph(ctx.node.original,
          {:width, message.width},
          {:height, message.height},
        ),
      )
    end

    def receive!(ctx : ReceiveContext, message : MouseMoved) : Nil
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mouse::PositionAlways) do |mouse, addr|
        next unless mouse.accepts?(message.mouse_id)

        ctx.submit.call(addr,
          Term.morph(mouse.original,
            {:l, message.x},
            {:t, message.y},
          ),
        )
      end

      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mousearea::PositionAlwaysWithMice) do |mousearea, addr|
        next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }

        ctx.submit.call(addr,
          Term.morph(mousearea.original,
            {mouse.index, :l, message.x},
            {mouse.index, :t, message.y},
          ),
        )
      end
    end

    def receive!(ctx : ReceiveContext, message : MouseDragged) : Nil
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mouse::PositionDrag) do |mouse, addr|
        next unless mouse.accepts?(message.mouse_id)

        ctx.submit.call(addr,
          Term.morph(mouse.original,
            {:l, message.x},
            {:t, message.y},
          ),
        )
      end

      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mousearea::PositionDragWithMice) do |mousearea, addr|
        next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }
        # Let the hit machinery define dl: _ and dt: _ first. Only then should we stream
        # l: _ and t: _.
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

    def receive!(ctx : ReceiveContext, message : MouseButtonPressed) : Nil
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mouse) do |mouse, addr|
        next unless mouse.accepts?(message.mouse_id)

        ctx.submit.call(addr, Term.morph(mouse.original, {message.button, message.clicks}))
      end

      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mousearea::WithMice) do |mousearea, addr|
        next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }

        ctx.submit.call(addr, Term.morph(mousearea.original, {mouse.index, message.button, message.clicks}))
      end
    end

    def receive!(ctx : ReceiveContext, message : MouseButtonReleased) : Nil
      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mouse) do |mouse, addr|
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

      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Mousearea::WithMice) do |mousearea, addr|
        next unless mouse = mousearea.mice.find { |mouse| mouse.id == message.mouse_id }
        next unless repr = mousearea.original[mouse.index]?.as_d?

        repr = repr.without(message.button)

        pass do
          next unless mousearea.is_a?(Mousearea::PositionDrag)
          next if Mouse.pressed?(repr)

          # Clear drag l, t, dl, dt when all mouse buttons are released.
          repr = repr.without(:l).without(:t).without(:dl).without(:dt)
        end

        ctx.submit.call(addr, Term.morph(mousearea.original, {mouse.index, repr}))
      end
    end

    def receive!(ctx : ReceiveContext, message : KeyPressed | RunePressed) : Nil
      case message
      in KeyPressed  then repr = message.key
      in RunePressed then repr = message.rune
      end

      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Input::KeyReceiver) do |input, addr|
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

        # Replace with updated.
        if pred.itemspart == repr.itemspart
          ctx.submit.call(addr, Term.of(original.with(index, repr)))
          next
        end

        # Insert.
        ctx.submit.call(addr, Term.of(original.replace(index...index, Term.rep(repr))))
      end
    end

    def receive!(ctx : ReceiveContext, message : KeyReleased | RuneReleased) : Nil
      case message
      in KeyReleased  then repr = message.key
      in RuneReleased then repr = message.rune
      end

      WindowGroup.each_subordinate(ctx.hg, ctx.addr, ctx.node, Input::KeyReceiver) do |input, addr|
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

    def process(wm : WindowManager, windows : Slice(Window), winprefix : Slice(Term), world : Term, event : WindowEvent) : Term
      # Filter based on window prefix of the automaton.
      return world unless winquery = event.key.as_d?
      return world unless winquery.items.starts_with?(winprefix)

      return world unless session = wm.join?(event.key)
      return world unless window_scene = session.scene?

      # Find the corresponding Window object.
      window = windows.find { |candidate| candidate.key == winquery }
      return world if window.nil?

      # Find the corresponding WindowGroup node.
      circuit = @recognizer.recognize_world(world)
      if circuit.is_a?(Rack::Inert)
        return world
      end

      hg = Rack::Hypergraph.new(circuit)
      winsuffix = winquery.items.move(winprefix.size)
      unless receiver = window_query?(hg, Rack::NodeAddr.empty, winsuffix, Slice(Term).empty, circuit) # ?!
        return world
      end

      window_node, window_addr = receiver

      # window_node : WindowGroup  /  [window _*]
      # window : Window

      schedule = Rack::NodeAddrRouter::Builder(Term).new
      blacklist = Set(Rack::NodeAddr).new

      # Focus control.
      pass do
        next unless press = event.message.as?(RunePressed)

        case press.rune
        when Term.of(:key, :tab)
          inputs = Pf::Kit.stack_array({Input::Focusable, Rack::NodeAddr})
          WindowGroup.each_subordinate(hg, window_addr, window_node, Input::Focusable) do |input, addr|
            inputs << {input, addr}
          end

          next if inputs.empty?

          # Focus first input if none are active.
          if inputs.none? { |input, _| input.is_a?(Input::Active) }
            input, addr = inputs.first
            schedule[addr] = Term.morph(input.original, {:focus, :wanted})
            blacklist << addr
            next
          end

          # active inactive _ -> wanted
          # _ active inactive -> inactive
          inputs.each_with_index do |(input, addr), index|
            if input.is_a?(Input::Inactive)
              pred, _ = inputs[(index - 1) % inputs.size]
              next unless pred.is_a?(Input::Active)

              schedule[addr] = Term.morph(input.original, {:focus, :wanted})
              blacklist << addr
              next
            end

            if input.is_a?(Input::Active)
              succ, _ = inputs[(index + 1) % inputs.size]
              next unless succ.is_a?(Input::Inactive)

              schedule[addr] = Term.of(input.original.without(:focus).replace(1u32...input.original.uitemsize, Term.rep))
              blacklist << addr
              next
            end
          end
        when Term.of(:key, :tab, shift: true)
          inputs = Pf::Kit.stack_array({Input::Focusable, Rack::NodeAddr})
          WindowGroup.each_subordinate(hg, window_addr, window_node, Input::Focusable) do |input, addr|
            inputs << {input, addr}
          end

          next if inputs.empty?

          # Focus last input if none are active.
          if inputs.none? { |input, _| input.is_a?(Input::Active) }
            input, addr = inputs.last
            schedule[addr] = Term.morph(input.original, {:focus, :wanted})
            blacklist << addr
            next
          end

          # _ inactive active -> wanted
          # inactive active _ -> inactive
          inputs.each_with_index do |(input, addr), index|
            if input.is_a?(Input::Active)
              pred, _ = inputs[(index - 1) % inputs.size]
              next unless pred.is_a?(Input::Inactive)

              schedule[addr] = Term.of(input.original.without(:focus).replace(1u32...input.original.uitemsize, Term.rep))
              blacklist << addr
              next
            end

            if input.is_a?(Input::Inactive)
              succ, _ = inputs[(index + 1) % inputs.size]
              next unless succ.is_a?(Input::Active)

              schedule[addr] = Term.morph(input.original, {:focus, :wanted})
              blacklist << addr
              next
            end
          end
        when Term.of(:key, :escape)
          WindowGroup.each_subordinate(hg, window_addr, window_node, Input::Active) do |input, addr|
            schedule[addr] = Term.of(input.original.without(:focus).replace(1u32...input.original.uitemsize, Term.rep))
            blacklist << addr
          end
        end
      end

      # Direct event message to the WindowGroup node.
      submit = ->(addr : Rack::NodeAddr, proposal : Term) do
        return if addr.in?(blacklist)
        schedule[addr] = proposal
      end

      ctx = ReceiveContext.new(hg, window.spec, window_scene, window_node, window_addr, submit)
      receive!(ctx, event.message)

      Rack.apply(circuit, schedule.router)
    end

    def focus_transfer!(schedule, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : WindowGroup) : Nil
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

    def focus_transfer!(schedule, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node) : Nil
      case node
      in Rack::IInert, Rack::IGnd, Rack::IAutonomy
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
    def focus_transfer(world : Term) : Term
      circuit = @recognizer.recognize_world(world)
      if circuit.is_a?(Rack::Inert)
        return world
      end

      hg = Rack::Hypergraph.new(circuit)
      addr = Rack::NodeAddr.empty
      schedule = Rack::NodeAddrRouter::Builder(Term).new
      focus_transfer!(schedule, hg, addr, circuit)

      Rack.apply(circuit, schedule.router)
    end

    # FIXME: Event processing & focus transfer must be done wholly & separately
    # from step(), because step() can damage window specs from *windows*, on
    # whose freshness process() relies!!!!
    def step(wm : WindowManager, windows : Slice(Window), winprefix : Slice(Term), library : Term, world : Term, turn : Term, focus : Bool) : Term
      unless turn == Term.of(:step)
        return world
      end

      event = @queue.shift?
      # If we're not focused, just drop the event.
      if event && focus
        world = process(wm, windows, winprefix, world, event)
      end

      world = focus_transfer(world)

      @pool, frameseq = Rack.step(@ctx, @recognizer, @pool, library, world)
      frameseq.last.world
    end
  end

  struct MxRecognizer < Rack::Recognizer
    def recognize!(original : Term) : Rack::Node
      MxRack.recognize!(self, original)
    end

    def sweep : Nil
      if @cache.vertexcnt >= 512
        @cache.sweep
      end
    end
  end

  defcase Window, key : Term, spec : WindowSpec, scenery : Term

  # The first step of obtaining a visual projection of a circuit is to *distill*
  # it. The result is a tree that consists of visual and related nodes.
  module Visualize
    extend self

    alias Node = Leaf | Gnd | Site | Mousearea | Visual | Guard | Group |
                 Window | Automaton | Ensemble | AddrStep | AutomatonIdStep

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

    defrecord Automaton,
      original : Term::Dict,
      children : Slice(Node)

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
      in Rack::IInert, Rack::IGnd, Rack::IAutonomy, Rack::Scope, Rack::ICircuit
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

    # Scans *circuit* for visual components.
    def components(circuit : Rack::ICircuit) : ComponentArray
      sink = Pf::Kit.stack_array({Term, Term}, 32)

      hg = Rack::Hypergraph.new(circuit)
      addr = Rack::NodeAddr.empty
      circuit.fanout.each do |node|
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
    def distill(ctx : DistillContext, components : ComponentArray, node : Rack::IInert | Rack::IAutonomy) : Slice(Node)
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

    # Handles the `mxrack.automaton` ground node.
    #
    # NOTE: We can't cache AutomatonLeaf because its #original is the same as the #original
    # of its #draft. Now, *node* is an AutomatonLeaf and #draft is a Root. So we'd have an
    # unfortunate key collision in the cache.
    def distill(ctx : DistillContext, components : ComponentArray, node : MxRack::AutomatonLeaf) : Slice(Node)
      subctx = DistillContext.new(ctx.cache, ctx.microfold)
      # Nested automata shouldn't be aware of the parent's components. They should only
      # be aware of their own.
      components = components(node.present)

      # distill() descends into #present rather than #draft. #present is most often
      # #draft, but sometimes it is a historical snapshot of draft -- or something
      # else entirely, for that matter . . .
      children = Pf::Kit.stack_array(Node)
      distill(ctx, components, node.present).each do |distilled_child|
        children << AutomatonIdStep.wrap(AutomatonId[node.key], distilled_child)
      end

      automaton = Automaton.new(node.original_dict, children.to_unsafe_readonly_slice!)
      Slice[automaton.as(Node)]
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
          case value = pair.value
          in Edge
            # x: @mode
            expr = value.term
          in Expr
            # x: ^(= @mode insert)
            expr = value.term
          end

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

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Group | Window | Ensemble) : Slice(NodeInstance)
      offspring = Pf::Kit.stack_array(Node)

      node.children.each do |child|
        instances = instantiate(hg, addr, child)
        offspring.concat(instances)
      end

      group = node.copy_with(children: offspring.to_unsafe_readonly_slice!)
      Slice[group.as(NodeInstance)]
    end

    private def instantiate(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Automaton) : Slice(NodeInstance)
      Slice(NodeInstance).empty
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
    # with `Leaf`. It also removes `Automaton` nodes. The result is a list of
    # corresponding *instance roots*.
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
  end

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

  def transcribe(window : Window) : Term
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

  def transcribe(windows : Slice(Window)) : Term
    result = Term::Dict.build do |commit|
      windows.each do |window|
        commit << transcribe(window)
      end
    end
    Term.of(result)
  end

  defrecord ReflectContext,
    cache : Visualize::DistillCache,
    microfold : Microfold::Codex,
    hg : Rack::Hypergraph

  def reflect(ctx : ReflectContext, id : NodeId, node : Rack::IInert | Rack::IAutonomy | Rack::IGnd) : Term
    node.original
  end

  def reflect(ctx : ReflectContext, id : NodeId, node : AutomatonLeaf) : Term
    id = NodeId.new(id.automaton.append(node.key), Rack::NodeAddr.empty)
    windows = windows(ctx.cache, ctx.microfold, id, node.present)
    hg = Rack::Hypergraph.new(node.draft)
    subctx = ReflectContext.new(ctx.cache, ctx.microfold, hg)
    result = reflect(ctx, id, node.draft)
    Term.morph(result, {1, 1, :windows, transcribe(windows)})
  end

  def reflect(ctx : ReflectContext, id : NodeId, node : Rack::Mixture) : Term
    successor = reflect(ctx, id, node.successor)
    if successor == node.successor.original
      return node.original
    end

    node.fold.call(successor)
  end

  def reflect(ctx : ReflectContext, id : NodeId, node : Rack::Scope) : Term
    reflect(ctx, id, node.successor)
  end

  def reflect(ctx : ReflectContext, id : NodeId, node : Rack::IParent) : Term
    summary = Rack.summarize(node)
    unless summary.includes?(AutomatonLeaf)
      return node.original
    end

    schedule = Pf::Kit.stack_array({UInt32, Term})

    node.fanout.each_node_with_key do |child, key|
      successor = reflect(ctx, id.append(key), child)
      next if child == successor

      schedule << {key, successor}
    end

    if schedule.empty?
      return node.original
    end

    result = node.original_dict.transaction do |commit|
      schedule.each do |key, successor|
        commit.with(key, successor)
      end
    end

    Term.of(result)
  end

  def reflect(ctx : ReflectContext, id : NodeId, node : Rack::Guard) : Term
    summary = Rack.summarize(node)
    unless summary.includes?(AutomatonLeaf)
      return node.original
    end
    unless node.passable?(ctx.hg, id.addr)
      return node.original
    end

    reflect(ctx, id, node.successor)
  end

  def visualize(cache : Visualize::DistillCache, microfold : Microfold::Codex, recognizer : Rack::Recognizer, world : Term) : {Slice(Window), Term}
    circuit = recognizer.recognize_world(world)
    if circuit.is_a?(Rack::Inert) # E.g. *world* is `42`.
      return Slice(Window).empty, world
    end

    id = NodeId.empty
    hg = Rack::Hypergraph.new(circuit)
    reflected = reflect(ReflectContext.new(cache, microfold, hg), id, circuit)
    windows = windows(cache, microfold, id, circuit)
    {windows, reflected}
  end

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

  def answer_map(scene : Scenery::Scene) : Slice(Answer)
    # Convert OriginBox -> Box.
    box = scene.box.translate(Scenery::Point[0, 0])
    answers(scene.root.node, box, scene.vbox)
  end

  def windows(cache : Visualize::DistillCache, microfold : Microfold::Codex, id : NodeId, circuit : Rack::ICircuit) : Slice(Window)
    components = Visualize.components(circuit)

    ctx = Visualize::DistillContext.new(cache, microfold)
    distilled_roots = Visualize.distill(ctx, components, circuit).map do |root|
      Visualize::AutomatonIdStep.wrap(id.automaton, Visualize::AddrStep.wrap(id.addr, root))
    end

    hg = Rack::Hypergraph.new(circuit)
    instance_roots = Visualize.instantiate(hg, distilled_roots)
    situated_roots = Visualize.situate(instance_roots)
    staging_windows = Visualize.render(microfold, situated_roots)

    if staging_windows.size > 1
      window_keys = staging_windows.to_bag(&.key)
    end

    staging_windows.to_compact_readonly_slice do |staging_window|
      # Keys collide! Suppress all colliding windows.
      next unless window_keys.nil? || window_keys.count(staging_window.key) == 1

      Window.new(Term.of(staging_window.key), staging_window.spec, staging_window.scenery)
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
      @recognizer = MxRecognizer.new
      @automata = {} of AutomatonId => Automaton
      @mixin_digests = Slice(Term::Str).empty # FIXME: Term::Digest
      @windows = Slice(Window).empty
      @distill_cache = Visualize::DistillCache.new
    end

    private def update_draft(seed_report : LiveDocument::Reused) : Nil
      # If seed was reused, keep the current draft.
    end

    private def update_draft(seed_report : LiveDocument::ReusedWithWarn) : Nil
      Console.display(@outp, Console::ErrLog.new(seed_report.message.ucfirst))
      # If seed was reused, keep the current draft.
    end

    private def update_draft(seed_report : LiveDocument::ReusedWithErr) : Nil
      Console.display(@outp, Console::ErrLog.new(seed_report.message.ucfirst))
      # If seed was reused, keep the current draft.
    end

    private def update_draft(seed_report : LiveDocument::Loaded) : Nil
      unless merged = LiveDocument.merge3?(seed_report.prev, @draft.latest, seed_report.document)
        Console.display(@outp, Console::NoteLog.new("Cannot merge changes automatically, do you wish to do a full reload? [y/]"))
        if gets == "y"
          @draft.set(seed_report.document)
          Console.display(@outp, Console::NoteLog.new("Fully reloaded seed"))
        end
        return
      end

      @draft.set(merged)
      Console.display(@outp, Console::NoteLog.new("Reloaded seed"))
    end

    # TODO: Automaton GC (teardown automaton & delete from @automata when it disappears from the circuit)

    def step_at(library : Term, auid : AutomatonId, winprefix : Slice(Term), world : Term, turn : Term, focus : Bool) : Term
      automaton = @automata.put_if_absent(auid) { Automaton.new(auid, @signal, @recognizer) }
      automaton.step(@wm, @windows, winprefix, library, world, turn, focus)
    end

    {% if flag?(:docs) %}
      # Walks recursively down *node* to each `AutomatonLeaf`. On `AutomatonLeaf`,
      # calls `step_at`. Returns the resulting *node* term, and a boolean indicating
      # whether automata were found in *node*. When there are no automata in *node*,
      # the returned term is the same as *node*'s original term.
      def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::Node) : {Term, Bool}
      end
    {% end %}

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::IInert | Rack::IAutonomy | Rack::IGnd) : {Term, Bool}
      {node.original, false} # automata not hit
    end

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : AutomatonLeaf) : {Term, Bool}
      id = NodeId.new(id.automaton.append(node.key), Rack::NodeAddr.empty)

      turn = node.workspace[:turn]? || Term.of(:step)
      if depth == id.automaton.size
        # This automaton is at the target depth.
        focus = node.workspace[:focus]? == Term.of(true)
        return step_at(library, id.automaton, winprefix, node.original, turn, focus), true # automata hit
      end

      # Deeper automata must be stepped.

      # Only descend into automata whose turn: step.
      unless turn == Term.of(:step)
        return node.original, false # automata not hit
      end

      hg = Rack::Hypergraph.new(node.draft)
      step_into(library, hg, id, depth, winprefix, node.draft)
    end

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::Mixture) : {Term, Bool}
      successor, hit = step_into(library, hg, id, depth, winprefix, node.successor)
      unless hit
        return node.original, false # automata not hit
      end

      {node.fold.call(successor), hit}
    end

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::Scope) : {Term, Bool}
      step_into(library, hg, id, depth, winprefix, node.successor)
    end

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : WindowGroup) : {Term, Bool}
      # NOTE: Since we step *into* *node*, and never stop *at* node, it's fine to
      # append *node*'s own key to winprefix here, even though *node*'s winprefix
      # shouldn't include it yet -- only its children should.
      step_into_parent(library, hg, id, depth, winprefix.append(node.key), node)
    end

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::IParent) : {Term, Bool}
      step_into_parent(library, hg, id, depth, winprefix, node)
    end

    # :nodoc:
    def step_into_parent(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::IParent) : {Term, Bool}
      summary = Rack.summarize(node)
      unless summary.includes?(AutomatonLeaf)
        return node.original, false # automata not hit
      end

      hit = false
      schedule = Pf::Kit.stack_array({UInt32, Term})

      node.fanout.each_node_with_key do |child, key|
        successor, sub_hit = step_into(library, hg, id.append(key), depth, winprefix, child)
        next unless sub_hit

        hit = true
        schedule << {key, successor}
      end

      result = node.original_dict.transaction do |commit|
        schedule.each do |key, successor|
          commit.with(key, successor)
        end
      end

      {Term.of(result), hit}
    end

    # :nodoc:
    def step_into(library : Term, hg : Rack::Hypergraph, id : NodeId, depth : UInt32, winprefix : Slice(Term), node : Rack::Guard) : {Term, Bool}
      summary = Rack.summarize(node)
      unless summary.includes?(AutomatonLeaf)
        return node.original, false # automata not hit
      end

      unless node.passable?(hg, id.addr)
        return node.original, false # automata not hit
      end

      step_into(library, hg, id, depth, winprefix, node.successor)
    end

    def step(library : Term, world : Term, depth : UInt32) : {Term, Bool}
      auid = AutomatonId.empty
      winprefix = Slice(Term).empty

      if depth.zero?
        turn = Term.of(:step)
        # The implicit toplevel automaton is always focused.
        focus = true
        return step_at(library, auid, winprefix, world, turn, focus), true # automata hit
      end

      circuit = @recognizer.recognize_world(world)
      if circuit.is_a?(Rack::Inert)
        return world, false # automata not hit
      end

      hg = Rack::Hypergraph.new(circuit)
      step_into(library, hg, NodeId.empty, depth, winprefix, circuit)
    end

    # :nodoc:
    def step_turnover(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::IInert | Rack::IAutonomy | Rack::IGnd) : Term
      node.original
    end

    # :nodoc:
    def step_turnover(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : AutomatonLeaf) : Term
      Term.case(node.original) do
        matchpi %{[automaton spec←(_ {¦ turn: step}) _*]} do
          # Remember to recursively turnover draft children.
          hg = Rack::Hypergraph.new(node.draft)
          addr = Rack::NodeAddr.empty
          result = step_turnover(hg, addr, node.draft)
          # (automaton (_ {turn: ⏏}) _*)
          Term.morph(result, {1, 1, :turn, :inspect})
        end

        otherwise { node.original }
      end
    end

    # :nodoc:
    def step_turnover(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Mixture) : Term
      successor = step_turnover(hg, addr, node.successor)
      if successor == node.successor.original
        return node.original
      end

      node.fold.call(successor)
    end

    # :nodoc:
    def step_turnover(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Scope) : Term
      step_turnover(hg, addr, node.successor)
    end

    # :nodoc:
    def step_turnover(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::IParent) : Term
      summary = Rack.summarize(node)
      unless summary.includes?(AutomatonLeaf)
        return node.original
      end

      result = node.original_dict.transaction do |commit|
        node.fanout.each_node_with_key do |child, key|
          commit.with(key, step_turnover(hg, addr.append(key), child))
        end
      end
      Term.of(result)
    end

    # :nodoc:
    def step_turnover(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Guard) : Term
      summary = Rack.summarize(node)
      unless summary.includes?(AutomatonLeaf)
        return node.original
      end

      unless node.passable?(hg, addr)
        return node.original
      end

      step_turnover(hg, addr, node.successor)
    end

    # Finalization is required to transition `turn: step` automata to `turn: inspect`
    # properly. We can't do this as we ascend `step_into`, because we'd block any
    # nested automata from ever stepping and finalizing (an automaton is passable
    # only while its `turn: step`).
    def step_turnover(world : Term) : Term
      circuit = @recognizer.recognize_world(world)
      if circuit.is_a?(Rack::Inert)
        return world
      end

      hg = Rack::Hypergraph.new(circuit)
      addr = Rack::NodeAddr.empty
      step_turnover(hg, addr, circuit)
    end

    # Steps *world* and all automata in it recursively.
    def step(library : Term, world : Term) : Term
      # Evaluate automata top-down, breadth-first (IDDFS).
      256u32.times do |depth|
        world, hit = step(library, world, depth)
        break unless hit
      end

      step_turnover(world)
    end

    # :ditto:
    def step(library : Rack::Root, world : Rack::Inert) : Term
      world.original
    end

    private def themes!(sink : Pf::Kit::HybridArray, hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node) : Nil
      if node.is_a?(ThemeMixin)
        sink << node.contribution
        return
      end

      case node
      in Rack::IInert, Rack::IAutonomy, Rack::IGnd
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

    def themes(*worlds : Term) : Slice(Term::Dict)
      sink = Pf::Kit.stack_array(Term::Dict)

      worlds.each do |world|
        circuit = @recognizer.recognize_world(world)
        next if circuit.is_a?(Rack::Inert)

        hg = Rack::Hypergraph.new(circuit)
        addr = Rack::NodeAddr.empty
        themes!(sink, hg, addr, circuit)
      end

      sink.to_unsafe_readonly_slice!
    end

    private def reply(hg : Rack::Hypergraph, id : AutomatonId, addr : Rack::NodeAddr, node : Rack::IInert | Rack::IAutonomy | Rack::IGnd, fn) : Term
      node.original
    end

    private def reply(hg : Rack::Hypergraph, id : AutomatonId, addr : Rack::NodeAddr, node : AutomatonLeaf, fn) : Term
      # If the automaton is inspecting something else other than the draft, do not descend
      # into it.
      unless node.present.same?(node.draft)
        return node.original
      end

      id = id.append(node.key)

      # Let *fn* rewrite *draft* if it wants to.
      draft_world = fn.call(node.draft, id)

      draft_circuit = @recognizer.recognize_world(draft_world)
      if draft_circuit.is_a?(Rack::Inert)
        return draft_world
      end

      # Proceed deeper, into nested automata in *draft circuit*. Note that with
      # *draft circuit*, which is a Rack::Root, we're guaranteed its Root#original : Term ==
      # AutomatonLeaf#original : Term.
      reply(hg, id, addr, draft_circuit, fn)
    end

    private def reply(hg : Rack::Hypergraph, id : AutomatonId, addr : Rack::NodeAddr, node : Rack::Mixture, fn) : Term
      successor = reply(hg, id, addr, node.successor, fn)
      if successor == node.successor.original
        return node.original
      end

      node.fold.call(successor)
    end

    private def reply(hg : Rack::Hypergraph, id : AutomatonId, addr : Rack::NodeAddr, node : Rack::Scope, fn) : Term
      reply(hg, id, addr, node.successor, fn)
    end

    private def reply(hg : Rack::Hypergraph, id : AutomatonId, addr : Rack::NodeAddr, node : Rack::IParent, fn) : Term
      summary = Rack.summarize(node)
      unless summary.includes?(AutomatonLeaf)
        return node.original
      end

      result = node.original_dict.transaction do |commit|
        node.fanout.each_node_with_key do |child, key|
          commit.with(key, reply(hg, id, addr, child, fn))
        end
      end
      Term.of(result)
    end

    private def reply(hg : Rack::Hypergraph, id : AutomatonId, addr : Rack::NodeAddr, node : Rack::Guard, fn) : Term
      summary = Rack.summarize(node)
      unless summary.includes?(AutomatonLeaf)
        return node.original
      end
      unless node.passable?(hg, addr)
        return node.original
      end

      reply(hg, id, addr, node.successor, fn)
    end

    def reply(world : Term, &fn : Rack::Root, AutomatonId -> Term) : Term
      circuit = @recognizer.recognize_world(world)
      if circuit.is_a?(Rack::Inert)
        return world
      end

      # There is an implicit root automaton at the toplevel. It behaves somewhat differently
      # from `mxrack.automaton`, but it is still an automaton "at its heart".
      world = fn.call(circuit, AutomatonId.empty)

      # Recognize it again because *fn* might have changed something...
      circuit = @recognizer.recognize_world(world)
      if circuit.is_a?(Rack::Inert)
        return world
      end

      # Find nested automata.
      hg = Rack::Hypergraph.new(circuit)
      reply(hg, AutomatonId.empty, Rack::NodeAddr.empty, circuit, fn)
    end

    private def each_mousearea(hg : Rack::Hypergraph, addr : Rack::NodeAddr, node : Rack::Node, fn) : Nil
      if node.is_a?(Mousearea)
        fn.call(node, addr)
        return
      end

      case node
      in Rack::IInert, Rack::IAutonomy, Rack::IGnd
      in Rack::Mixture, Rack::Scope
        each_mousearea(hg, addr, node.successor, fn)
      in Rack::IParent
        summary = Rack.summarize(node)
        return unless summary.includes?(Mousearea)

        node.fanout.each_node_with_key do |child, key|
          each_mousearea(hg, addr.append(key), child, fn)
        end
      in Rack::Guard
        summary = Rack.summarize(node)
        return unless summary.includes?(Mousearea)
        return unless node.passable?(hg, addr)

        each_mousearea(hg, addr, node.successor, fn)
      end
    end

    def each_mousearea(circuit : Rack::ICircuit, &fn : Mousearea, Rack::NodeAddr ->) : Nil
      hg = Rack::Hypergraph.new(circuit)
      addr = Rack::NodeAddr.empty
      each_mousearea(hg, addr, circuit, fn)
    end

    def reply(world : Term, table, hits : Slice(MouseHit), captured) : Term
      reply(world) do |root, automaton_id|
        schedule = Rack::NodeAddrRouter::Builder(Term).new

        # Sync mouseareas with hit info.
        each_mousearea(root) do |mousearea, addr|
          id = NodeId.new(automaton_id, addr)

          members = Pf::Kit.stack_array(MouseHit, 4)
          hits.each do |hit|
            next unless hit.mousearea.id == id
            members << hit
          end

          node = mousearea.original.as_d

          mousearea.mice.reverse_each do |mouse|
            next if members.any? { |member| member.mouse_id == mouse.id }
            next if mouse.id.in?(captured)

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

          if mousearea.is_a?(Mousearea::PositionDragWithMice)
            mousearea.mice.each do |mouse|
              next unless member = members.find { |member| member.mouse_id == mouse.id }
              next unless model = node[mouse.index]?.as_d?
              next if model.includes?(:dl) && model.includes?(:dt)
              next unless Mouse.pressed?(model)

              point = member.mousearea.point

              node = Term.morph(node,
                {mouse.index, :dl, point.x},
                {mouse.index, :dt, point.y},
              )
            end
          end

          schedule[addr] = Term.of(node)
        end

        # Apply assignments.
        if assignments = table[automaton_id]?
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
    end

    defrecord MouseHit, mouse_id : UInt64, mousearea : Mousearea::Hit

    def step(frameno : UInt64) : Nil
      @perf.stage("Update draft") do
        update_draft(@seed.latest)
      end

      @perf.stage("Update Microfold codex") do
        changed = false

        # Maybe the mixins changed.
        mixins = themes(@codices.mxrack.latest.document, @draft.latest)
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

      @perf.stage("Step visuals") do
        next unless microfold = @microfold # Microfold codex must be initialized

        @perf.stage("Visualize") do
          world = @draft.latest
          @windows, world = MxRack.visualize(@distill_cache, microfold, @recognizer, world)
          @draft.set(world)
        end

        @perf.stage("Submit Scenery to WM") do
          @windows.each do |window|
            session = @wm.connect(window.key)
            session.submit(window.spec, window.scenery)
          end
        end

        # FIXME: this is what we should be building in answer_map()!!!
        table = {} of AutomatonId => Hash(Rack::NodeAddr, Array({Term, Term}))
        hits = Pf::Kit.stack_array(MouseHit)
        captured = Set(UInt64).new

        @perf.stage("Gather answers and hits") do
          @windows.each do |window|
            session = @wm.connect(window.key)
            next unless scene = session.scene?

            answers = MxRack.answer_map(scene)
            answers.each do |answer|
              assignments = table.put_if_absent(answer.receiver.automaton) do
                {} of Rack::NodeAddr => Array({Term, Term})
              end
              bucket = assignments.put_if_absent(answer.receiver.addr) { [] of {Term, Term} }
              bucket << {answer.key, answer.value}
            end

            session.each_mouse_position do |mouse_id, mouse_point|
              # NOTE: We use the single-click query to get all nodes that were hit. Using
              # point query here would only get the topmost one. But we want to handle
              # occlusion ourselves to support `opacity: _` in mouseareas!
              hit_query = Scenery::HitQuery.new(mouse_point, mouse_point, :single)
              hit_tree = Scenery.hit(scene, hit_query)

              # NOTE: This must go after assignments from *answers* because they will reset
              # ?aim, which we update (set) below for each text that was hit. This way, all
              # *un*hit texts are reset by *answers*, and then all hit texts are set below!
              text_aims = Textoscope.text_aims(scene.root.node, scene.box.translate(Scenery::Point[0, 0]), hit_tree)
              text_aims.each do |text_aim|
                next unless text_aim.is_a?(Textoscope::QualifiedTextAim)

                assignments = table.put_if_absent(text_aim.id.automaton) do
                  {} of Rack::NodeAddr => Array({Term, Term})
                end
                bucket = assignments.put_if_absent(text_aim.id.addr) { [] of {Term, Term} }
                bucket << {Term.of(:"?aim"), text_aim.description}
              end

              if session.mouse_pressed?(mouse_id)
                captured << mouse_id
              end

              Mousearea.hits(hit_tree).each do |hit|
                hits << MouseHit.new(mouse_id, hit)
              end
            end
          end
        end

        @perf.stage("Broadcast answers") do
          @draft.set(reply(@draft.latest, table, hits.to_unsafe_readonly_slice!, captured))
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

      # TODO: This is fairly slow even in noop cases, check out why? The example
      # I tried is a single $Input, it takes 500µs-1ms per frame even when just
      # moving mouse over the window. Something's wrong... It should be
      # single digit µs
      #     The culprit appears to be Rack.situate?(). It then goes to descend() and
      #     scan_scope(). To address this, we need to: speed up edge/place lookups (somehow!),
      #     and/or think about caching them, and improve NodeAddr representation so that
      #     it fits longer paths inline -- some of the cost is in NodeAddr allocation.
      @perf.stage("Step automata") do
        @draft.set(step(@codices.mxrack.latest.document, @draft.latest))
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
      @wm.has_windows? || @automata.any? { |_, automaton| automaton.pending? }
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
        #
        # NOTE: Do not break out on version=0, which is the initial draft (different from
        # the seed!). We want to wait until the seed loads, and only become quiescent
        # on the seed -- not on the initial draft!!
        if pending? || version1.zero?
          epoch = @signal.wait(epoch)
          next
        end

        break
      end
    end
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
  def run(outp : IO, signal : BlockingSignal, eventq : EventQueue, argconf : ArgConf, argv : Term) : Nil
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
    --stat
      Print statistics for each frame.
    --live
      EXPERIMENTAL: Watch for changes to the seed source and attempt to merge them.
      Failed merges prompt full reload.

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
      argv = Term.of(args[argsep + 1..])
    else
      args_conf = args.dup
      argv = Term.of
    end

    flags = ArgFlags::None
    flags |= ArgFlags::Quiet if args_conf.delete("--quiet")
    flags |= ArgFlags::Stat if args_conf.delete("--stat")
    flags |= ArgFlags::Live if args_conf.delete("--live")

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

MxRack.run

{% skip_file %}

seed = ML.document(<<-'WWML')
(form @xf
  (group
    (outlet @x 1)
    (outlet (readonly (space @y))))
  (outlet @z 2))

(cell @xs (3))
(feed (@xs front) (@xf back))

;; (form (arena @xf)
;;   (outlet (readonly @x) 100)
;;   (outlet @y 200))
;; (feed (@xf front) @y)
;; (feed (@xf back) @z)
;; (cell @y)
;; (cell @z)

;;(cell @root (1 2 3 4))
;;(part (@root @x) ⟨±x⟩°)
;;(discard @x)

;;(cell @root {x: 100, y: 200})
;;(part (@root @x) {¦ x_})
;;(view (@x ±n @x) ^(+ x 1))

 ;; (cell @input 0)
 ;; (cell @output)
 ;; (transfer (@input ±n @output) ^n)

 ;; (cell @root
 ;;   {xs: (1 2 3),
 ;;    y: 4,
 ;;    zs: ({a: 5, b: 6} {a: 7, b: 8}),
 ;;    responses: ()})
 ;; (part (@root @xs) {¦ xs_})
 ;; (part (@root @y) {¦ y_})
 ;; (part (@root @zs) {¦ zs_})
 ;; (part (@root @responses) {¦ responses_})
 ;; (part (@xs @x) (x_ _*))
 ;; (part (@zs @z) (z_ _*))
 ;; (part (@z @a) {¦ a_})
 ;; (part (@z @b) {¦ b_})
 ;; (backsys {@:x @:y @:a @:b @:responses}
 ;;   {¦ ±x ±y ±a ±b responses: (_* `back)}
 ;;     <> {(x): (), back: {^:x ^:y ^:a ^:b}})
WWML

signal = BlockingSignal.new
simulator = Rack::Simulator.new(signal, :frames)
world = seed

puts ML.display(seed, maxwidth: 80)

loop do
  world, effect = simulator.blocking_next(world)
  case effect
  in Rack::Simulator::Display
    puts ML.display(effect.frame, maxwidth: 80)
    sleep 1.second
  in Rack::Simulator::Halt
    break
  end
end
