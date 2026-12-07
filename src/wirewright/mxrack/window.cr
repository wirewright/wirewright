module Ww::MxRack
  # Represents a window projection of a circuit or its part. Use `projections` to
  # obtain from a circuit.
  defcase Window,
    addr : D7::NodeAddr,
    scenery : Term,
    inputs : Slice(Input),
    mice : Slice(Mouse),
    mouseareas : Slice(MouseArea),
    questions : Array(Question),
    spec : WindowSpec

  class Window
    def key : Term
      @spec.key
    end
  end

  defrecord WindowNode,
    addr : D7::NodeAddr,
    tree : D7::GroupNode

  # :nodoc:
  SYM_WINDOW = Term.of(:window)

  # Recognizes `mxrack.window` nodes in *tree* and returns them.
  def window_nodes(tree : D7::ParseTree) : Slice(WindowNode)
    case tree
    in D7::InertLeaf, D7::GndLeaf
      Slice(WindowNode).empty
    in D7::MixtureNode, D7::ScopeNode
      window_nodes(tree.child)
    in D7::CircuitNode
      window_nodes(tree.to_group)
    in D7::GroupNode
      unless tree.summary.has_head?(SYM_WINDOW)
        return Slice(WindowNode).empty
      end

      results = Pf::Kit.stack_array(WindowNode, 4)

      # We descend further into the window because it could contain nested
      # windows (think dialog boxes of some sort).
      tree.children.zip(tree.feature.range) do |child, key|
        addr = D7::NodeAddr[key]

        window_nodes(child).each do |window_node|
          results << WindowNode.new(D7::NodeAddr.concat(addr, window_node.addr), window_node.tree)
        end
      end

      pass do
        # [window _*]
        node = tree.feature.node
        next unless head = node.items.first?
        next unless head == SYM_WINDOW

        results << WindowNode.new(D7::NodeAddr.empty, tree)
      end

      results.to_unsafe_readonly_slice!
    end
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

  class ViAddrSeq(Node)
    getter addr : D7::NodeAddr
    getter offset : UInt32
    getter successor : Node

    def initialize(@addr, @offset, @successor)
      while node = @successor.as?(ViAddrSeq(Node))
        @addr = D7::NodeAddr.concat(@addr, @offset, node.addr)
        @offset = node.offset
        @successor = node.successor
      end
    end

    def self.new(key : UInt32, offset : UInt32, successor : Node)
      new(D7::NodeAddr[key], offset, successor)
    end
  end

  @[::Flags]
  enum ViSummary
    HasQuestion
    HasWindow
    HasEnsemble
    HasSite
    HasInstantiable

    def self.of(node : ViRecognized::Node) : ViSummary
      summary = None

      case node
      in ViRecognized::Leaf
        summary |= HasQuestion if node.questions.present?
      in ViRecognized::Gnd
        summary |= HasQuestion if node.questions.present?
        summary |= HasInstantiable if node.pairs.present?
      in ViRecognized::Site
        summary |= HasSite
      in ViRecognized::Hitarea
      in ViRecognized::Visual
        summary |= HasInstantiable
      in ViRecognized::Guard
        summary |= HasInstantiable
        summary |= ViSummary.of(node.child)
      in ViRecognized::Group
        summary |= node.summary
      in ViRecognized::Ensemble
        summary |= HasEnsemble
        summary |= ViSummary.of(node.children)
      in ViAddrSeq(ViRecognized::Node),
         ViScopeStep(ViRecognized::Node)
        summary |= ViSummary.of(node.successor)
      end

      summary
    end

    def self.of(node : ViInstantiated::Node) : ViSummary
      summary = None

      case node
      in ViInstantiated::Leaf
        summary |= HasQuestion if node.questions.present?
      in ViInstantiated::Site
        summary |= HasSite
      in ViInstantiated::Hitarea
      in ViInstantiated::Group
        summary |= node.summary
      in ViInstantiated::Ensemble
        summary |= HasEnsemble
        summary |= ViSummary.of(node.children)
      in ViInstantiated::Thunk
        summary |= ViSummary.of(node.successor)
      in ViAddrSeq(ViInstantiated::Node),
         ViScopeStep(ViInstantiated::Node)
        summary |= ViSummary.of(node.successor)
      end

      summary
    end

    def self.of(node : ViSituated::Node) : ViSummary
      summary = None

      case node
      in ViSituated::Leaf
        summary |= HasQuestion if node.questions.present?
      in ViSituated::Hitarea
      in ViSituated::Group
        summary |= node.summary
      in ViSituated::Thunk
        summary |= ViSummary.of(node.successor)
      in ViAddrSeq(ViSituated::Node),
         ViScopeStep(ViSituated::Node)
        summary |= ViSummary.of(node.successor)
      end

      summary
    end

    def self.of(objects : Slice) : ViSummary
      objects.reduce(None) { |summary, object| summary | of(object) }
    end

    def self.of(head : Term, children : Slice(ViRecognized::Node), questions : Slice(ViRecognized::QuestionId), pairs : Slice(ViRecognized::Pair)) : ViSummary
      summary = of(children)
      summary |= HasWindow if head == Term.of(:window)
      summary |= HasInstantiable if pairs.present?
      summary |= HasQuestion if questions.present?
      summary
    end

    def self.of(head : Term, children : Slice, questions : Slice) : ViSummary
      summary = of(children)
      summary |= HasWindow if head == Term.of(:window)
      summary |= HasQuestion if questions.present?
      summary
    end
  end

  alias ViComponentList = Slice({Term, Term})

  module ViPairFormat
    extend self

    alias Any = None | Compact

    defrecord None
    defrecord Compact

    def render(format : None, term : Term) : Term
      term
    end

    def render(format : Compact, term : Term) : Term
      term.type.string? ? term : Term.of(ML.compact(term))
    end
  end

  defcase ViScopeStep(Node), key : Term, successor : Node

  module ViRecognized
    extend self

    alias Node = Leaf | Gnd | Site | Hitarea | Visual | Guard | Group | Ensemble |
                 ViScopeStep(Node) | ViAddrSeq(Node)

    defrecord Leaf, node : Term, questions : Slice(QuestionId)
    defrecord Gnd, node : Term::Dict, questions : Slice(QuestionId), pairs : Slice(Pair)
    defrecord Site
    defrecord Hitarea
    defrecord Visual, template : Alloy::CompiledTemplate

    defcase Guard, predicate : D7::PassablePredicate, child : Node

    defrecord Group,
      head : Term,
      children : Slice(Node),
      questions : Slice(QuestionId),
      pairs : Slice(Pair),
      pairspart : Term::Dict,
      summary : ViSummary

    struct Group
      def self.new(head : Term, children : Slice(Node), questions : Slice(QuestionId), pairs : Slice(Pair), pairspart : Term::Dict) : Group
        summary = ViSummary.of(head, children, questions, pairs)
        new(head, children, questions, pairs, pairspart, summary)
      end
    end

    defrecord QuestionId, name : Term::Sym

    defrecord Pair, key : Term, value : Edge | Expr, format : ViPairFormat::Any
    defrecord Edge, edge : Term
    defrecord Expr, expr : Term

    defrecord Ensemble, children : Slice(Node)

    # :nodoc:
    def questions_and_pairs(dict : Term::Dict) : {Slice(QuestionId), Slice(Pair)}
      questions = Pf::Kit.stack_array(QuestionId, 4)
      pairs = Pf::Kit.stack_array(Pair, 4)

      dict.each_entry(in: Term::Dict.pairspart) do |key, value|
        pass do
          next unless keysym = key.as_sym?
          next unless keysym.prefixed_by?('?')

          questions << QuestionId.new(keysym)
        end

        # This is rather hot so we can't afford M1 here. The pattern is roughly:
        #   key: (%any° @expr_ (^ expr_))
        pass do
          next unless candidate = value.as_itemsonly_d?
          next unless candidate.itemsize == 2

          head, _ = candidate

          case head
          when SYM_EDGE # @expr_
            pairs << Pair.new(key, value: Edge.new(Term.of(value)), format: ViPairFormat::None.new)
          when SYM_CARET # (^ expr_)
            _, expr = candidate
            pairs << Pair.new(key, value: Expr.new(expr), format: ViPairFormat::None.new)
          end
        end
      end

      {questions.to_unsafe_readonly_slice!, pairs.to_unsafe_readonly_slice!}
    end

    def recognize(node : Term) : Leaf | Gnd
      unless dict = node.as_d?
        return Leaf.new(node, Slice(QuestionId).empty)
      end

      questions, pairs = questions_and_pairs(dict)
      pairs.empty? ? Leaf.new(node, questions) : Gnd.new(dict, questions, pairs)
    end

    alias RecognizeCache = DependentCache({UInt64, ViComponentList, Term}, Slice(Node))

    def recognize(setup : WindowingSetup, components : ViComponentList, tree : D7::InertLeaf) : Slice(Node)
      node = tree.feature.node
      unless MxRack.visual?(setup.microfold, node)
        return Slice(Node).empty
      end

      Slice(Node).of(recognize(node))
    end

    def recognize!(setup : WindowingSetup, components : ViComponentList, tree : D7::InertLeaf | D7::GndLeaf) : Slice(Node)
      node = tree.feature.node

      Term.case(node) do
        matchpi %{[visual _*]} do
          template = Term.morph(Term.of(node.itemspart), {0, :"^splice"})
          comp = Alloy.compile(Alloy.recognize(template, components))
          Slice(Node).of(Visual.new(comp))
        end

        matchpi %{[p @edge_]} do
          questions, pairs = questions_and_pairs(node.as_d)
          pair = Pair.new(key: Term.of(1), value: Edge.new(edge), format: ViPairFormat::Compact.new)
          pairs = pairs.append(pair)
          Slice(Node).of(Gnd.new(node.as_d, questions, pairs))
        end

        matchpi %{[p (^ expr_)]} do
          questions, pairs = questions_and_pairs(node.as_d)
          pair = Pair.new(key: Term.of(1), value: Expr.new(expr), format: ViPairFormat::Compact.new)
          pairs = pairs.append(pair)
          Slice(Node).of(Gnd.new(node.as_d, questions, pairs))
        end

        matchpi %{[site]} do
          Slice(Node).of(Site.new)
        end

        matchpi %{[mousearea _*]} do
          Slice(Node).of(Hitarea.new)
        end

        otherwise do
          unless MxRack.visual?(setup.microfold, node)
            return Slice(Node).empty
          end

          Slice(Node).of(recognize(node))
        end
      end
    end

    def recognize(setup : WindowingSetup, components : ViComponentList, tree : D7::InertLeaf | D7::GndLeaf) : Slice(Node)
      setup.cache.put_if_absent({setup.epoch, components, tree.feature.node}) do
        recognize!(setup, components, tree)
      end
    end

    def recognize(setup : WindowingSetup, components : ViComponentList, tree : D7::MixtureNode | D7::ScopeNode) : Slice(Node)
      recognize(setup, components, tree.child)
    end

    def recognize(setup : WindowingSetup, components : ViComponentList, tree : D7::CircuitNode) : Slice(Node)
      recognize(setup, components, tree.to_group)
    end

    def recognize!(setup : WindowingSetup, components : ViComponentList, tree : D7::GroupNode) : Slice(Node)
      node = tree.feature.node
      predicate = tree.feature.passable

      children = Pf::Kit.stack_array(Node)
      tree.children.zip(tree.feature.range) do |child, key|
        recognize(setup, components, child).each do |successor|
          offset = 0u32
          children << ViAddrSeq(Node).new(key, offset, successor)
        end
      end

      visual = false

      Term.case(node) do
        # Force (window) and (automaton) nodes to be visual. Whereas for window that
        # makes sense, for automaton things are a little more nuanced. We actually omit
        # automaton from the resulting markup later on. But we need to know where
        # automata are in the tree to orient ourselves & make correct decisions in
        # later passes. So that's why we mark automaton as visual.
        matchpi %{[window _*]}, %{[automaton _*]} do
          visual = true
        end

        # Emit Ensemble. Again, all further processing is deferred at this point.
        matchpi %{[ensemble _*]} do
          return Slice(Node).of(Ensemble.new(children.to_unsafe_readonly_slice!))
        end

        otherwise { }
      end

      head = tree.feature.signature.try(&.head)
      if head.nil? || !(visual || MxRack.visual?(setup.microfold, node))
        Term.matchpi?(node, %{[automaton (key_ _) _*]}) do
          children.map! { |child| ViScopeStep(Node).new(key, child) }
        end

        case predicate
        in D7::Passable.class
        in D7::PassablePredicate
          children.map! { |child| Guard.new(predicate, child) }
        end

        return children.to_unsafe_readonly_slice!
      end

      questions, pairs = questions_and_pairs(node)

      group = Group.new(head, children.to_unsafe_readonly_slice!, questions, pairs, node.pairspart)

      Term.matchpi?(node, %{[automaton (key_ _) _*]}) do
        group = ViScopeStep(Node).new(key, group)
      end

      case predicate
      in D7::Passable.class
        Slice(Node).of(group)
      in D7::PassablePredicate
        Slice(Node).of(Guard.new(predicate, group))
      end
    end

    def recognize(setup : WindowingSetup, components : ViComponentList, tree : D7::GroupNode) : Slice(Node)
      setup.cache.put_if_absent({setup.epoch, components, Term.of(tree.feature.node)}) do
        recognize!(setup, components, tree)
      end
    end

    # :nodoc:
    def components(tree : D7::InertLeaf) : Slice({Term, Term})
      Slice({Term, Term}).empty
    end

    # :nodoc:
    def components(tree : D7::GndLeaf) : Slice({Term, Term})
      Term.case(tree.feature.node) do
        matchpi %{[rule pattern_ body_]} do
          Slice[{pattern, body}]
        end

        otherwise do
          Slice({Term, Term}).empty
        end
      end
    end

    # :nodoc:
    def components(tree : D7::MixtureNode | D7::ScopeNode) : Slice({Term, Term})
      components(tree.child)
    end

    # :nodoc:
    def components(tree : D7::CircuitNode) : Slice({Term, Term})
      components(tree.to_group)
    end

    # :nodoc:
    def components(tree : D7::GroupNode) : Slice({Term, Term})
      unless tree.summary.has_signature?(D7::NodeSignature.new(Term.of(:rule), 3))
        return Slice({Term, Term}).empty
      end

      rules = Pf::Kit.stack_array({Term, Term}, 8)
      tree.children.each do |child|
        rules.concat(components(child))
      end

      rules.to_unsafe_readonly_slice!
    end

    {% if flag?(:docs) %}
      # Returns visual component rules in *circuit*.
      def components(circuit : D7::ParseTree) : Slice({Term, Term})
      end
    {% end %}
  end

  module ViInstantiated
    extend self

    alias Prev = ViRecognized

    alias Node = Leaf | Site | Hitarea | Group | Ensemble | Thunk | ViScopeStep(Node) | ViAddrSeq(Node)

    alias Leaf = Prev::Leaf
    alias Site = Prev::Site
    alias Hitarea = Prev::Hitarea
    alias QuestionId = Prev::QuestionId

    defrecord Group,
      head : Term,
      children : Slice(Node),
      questions : Slice(QuestionId),
      pairspart : Term::Dict,
      summary : ViSummary

    struct Group
      def self.new(head : Term, children : Slice(Node), questions : Slice(QuestionId), pairspart : Term::Dict)
        summary = ViSummary.of(head, children, questions)
        new(head, children, questions, pairspart, summary)
      end
    end

    defrecord Ensemble, children : Slice(Node)

    # Instead of eagerly converting a potentially large input tree to a ViInstantiated,
    # we create thunks.
    defrecord Thunk, successor : Prev::Node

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
    private def evalf(hg : D7::Hypergraph, addr : D7::NodeAddr) : Nitrene::Eval
      Nitrene::Eval.new do |it, vars, expr|
        # (edge _)  (edge? _)
        next Nitrene.inert unless dict = expr.as_d?
        next Nitrene.inert unless dict.itemsonly?
        next Nitrene.inert unless dict.itemsize == 2
        next Nitrene.inert unless dict.probably_includes_any?(SYM_EDGE, SYM_EDGEP)

        head, _ = dict

        case head
        when SYM_EDGE # (edge _), more freq than EDGEP
          value = Rack.cell?(hg, hg.resolve(addr, expr)).try(&.value?)
          value || raise EvalAborted.new
        when SYM_EDGEP # (edge? _)
          _, name = expr
          value = Rack.cell?(hg, hg.resolve(addr, Term.of(:edge, name))).try(&.value?)
          value ? Term.of(:some, value) : Term.of(:none)
        else
          Nitrene.inert
        end
      end
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, node : Term::Dict, pairs : Slice(Prev::Pair)) : Term::Dict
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
          in Prev::Edge
            # x: @mode
            expr = value.edge
          in Prev::Expr
            # x: ^(= @mode insert)
            expr = value.expr
          end

          begin
            vars = Term[]
            result = Nitrene.eval(it, vars, expr)

            # For example:
            #   (cell @name "Bob")
            #   (cell @hover true)
            #   (p "Hello" ⏏hover: ^@hover⏏)            -> (p "Hello" ⏏hover: true⏏)
            #   (p "Hello" ⏏hover: ^(= @name "Alice")⏏) -> (p "Hello" ⏏hover: false⏏)
            commit.with(pair.key, ViPairFormat.render(pair.format, result))
          rescue EvalAborted
            # Omit if any edge is undefined. For example:
            #   (module {}
            #     (p "Hello" ⏏hover: ^@hover⏏)) -> (p "Hello")
            commit.without(pair.key)
          end
        end
      end
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : Prev::Leaf | Prev::Site | Prev::Hitarea) : Slice(Node)
      Slice(Node).of(input)
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : Prev::Gnd) : Slice(Node)
      instance = instantiate(hg, addr, input.node, input.pairs)
      leaf = Leaf.new(Term.of(instance), input.questions)
      Slice(Node).of(leaf)
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : Prev::Visual) : Slice(Node)
      rep = Alloy.render_rep(input.template, composite: evalf(hg, addr))
      rep.to_readonly_slice do |instance|
        Leaf.new(instance, Slice(QuestionId).empty).as(Node)
      end
    rescue EvalAborted
      Slice(Node).empty
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : Prev::Guard) : Slice(Node)
      # Impassable GroupNodes must not make it into the visual tree. For instance:
      #
      #   (cell @x 0)
      #   (guard (@x 0) (p "x is 0"))
      #   (guard (@x 1) (p "x is 1"))
      #
      # Only the first `p` should be visible.
      unless input.predicate.call(hg, addr)
        return Slice(Node).empty
      end

      instantiate(hg, addr, input.child)
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : Prev::Group) : Slice(Node)
      unless input.summary.has_instantiable?
        return Slice(Node).of(Thunk.new(input))
      end

      children = Pf::Kit.stack_array(Node, 8)
      input.children.each do |child|
        children.concat(instantiate(hg, addr, child))
      end

      pairspart = instantiate(hg, addr, input.pairspart, input.pairs)
      group = Group.new(input.head, children.to_unsafe_readonly_slice!, input.questions, pairspart)
      Slice(Node).of(group)
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : Prev::Ensemble) : Slice(Node)
      children = Pf::Kit.stack_array(Node, 8)
      input.children.each do |child|
        children.concat(instantiate(hg, addr, child))
      end

      Slice(Node).of(Ensemble.new(children.to_unsafe_readonly_slice!))
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : ViAddrSeq(Prev::Node)) : Slice(Node)
      instantiate(hg, D7::NodeAddr.concat(addr, input.offset, input.addr), input.successor).to_readonly_slice do |successor|
        ViAddrSeq(Node).new(input.addr, input.offset, successor).as(Node)
      end
    end

    # :nodoc:
    def instantiate(hg : D7::Hypergraph, addr : D7::NodeAddr, input : ViScopeStep(Prev::Node)) : Slice(Node)
      instantiate(hg, addr, input.successor).to_readonly_slice do |successor|
        ViScopeStep(Node).new(input.key, successor).as(Node)
      end
    end

    # *Instantiates* zero or more *roots*.
    #
    # Instantiation turns recognized nodes `Prev::Node` into instantiated nodes
    # `ViInstantiated::Node`. Instantiation subtracts many types via evaluation.
    #
    # The instantiation pass is inherently adverse to memoization because it requires
    # knowledge of the full hypergraph *hg*, and knowledge of the global node address
    # of each node of interest. Instead, to skip work, we rely on summaries computed
    # during the recognition pass to skip work where possible (through `Thunk` thunks).
    def instantiate(hg : D7::Hypergraph, roots : Slice(Prev::Node)) : Slice(Node)
      results = Pf::Kit.stack_array(Node, 4)
      roots.each do |root|
        results.concat(instantiate(hg, D7::NodeAddr.empty, root))
      end
      results.to_unsafe_readonly_slice!
    end

    # :nodoc:
    def unwrap(node : Prev::Leaf | Prev::Site | Prev::Hitarea) : Node
      node
    end

    # :nodoc:
    def unwrap(node : Prev::Gnd | Prev::Visual | Prev::Guard) : Node
      raise TypeCastError.new
    end

    # :nodoc:
    def unwrap(node : Prev::Group) : Node
      children = node.children.to_readonly_slice { |child| Thunk.new(child).as(Node) }
      Group.new(node.head, children, node.questions, node.pairspart)
    end

    # :nodoc:
    def unwrap(node : Prev::Ensemble) : Node
      children = node.children.to_readonly_slice { |child| Thunk.new(child).as(Node) }
      Ensemble.new(children)
    end

    # :nodoc:
    def unwrap(node : ViAddrSeq(Prev::Node)) : Node
      ViAddrSeq(Node).new(node.addr, node.offset, unwrap(node.successor))
    end

    # :nodoc:
    def unwrap(node : ViScopeStep(Prev::Node)) : Node
      ViScopeStep(Node).new(node.key, unwrap(node.successor))
    end

    def unwrap(cast : Thunk) : Node
      unwrap(cast.successor)
    end
  end

  module ViSituated
    extend self

    alias Prev = ViInstantiated

    alias Node = Leaf | Hitarea | Group | Thunk

    defrecord Leaf, addr : D7::NodeAddr, node : Term, questions : Slice(Question)
    defrecord Hitarea, addr : D7::NodeAddr

    defrecord Group,
      addr : D7::NodeAddr,
      scope : Slice(Term),
      head : Term,
      children : Slice(Node),
      questions : Slice(Question),
      pairspart : Term::Dict,
      summary : ViSummary

    struct Group
      def self.new(addr : D7::NodeAddr, scope : Slice(Term), head : Term, children : Slice(Node), questions : Slice(Question), pairspart : Term::Dict)
        summary = ViSummary.of(head, children, questions)
        new(addr, scope, head, children, questions, pairspart, summary)
      end
    end

    # Instead of eagerly converting a potentially large instance tree to a ViSituated
    # node we create thunks.
    defrecord Thunk, addr : D7::NodeAddr, scope : Slice(Term), successor : Prev::Node

    # :nodoc:
    def situate(input : Prev::Leaf, addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      questions = input.questions.to_readonly_slice { |question| Question.new(addr, Term.of(question.name)) }
      Slice(Node).of(Leaf.new(addr, input.node, questions))
    end

    # :nodoc:
    def situate(input : Prev::Hitarea, addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      Slice(Node).of(Hitarea.new(addr))
    end

    # :nodoc:
    def situate(input : Prev::Site, addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      arg = argq.shift?
      arg ? Slice(Node).of(arg) : Slice(Node).empty
    end

    # :nodoc:
    def situate(input : Prev::Group, addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      unless input.summary.has_ensemble? || (argq.present? && input.summary.has_site?)
        return Slice(Node).of(Thunk.new(addr, scope, input))
      end

      children = Pf::Kit.stack_array(Node, 8)
      input.children.each do |child|
        children.concat(situate(child, addr, scope, argq))
      end

      questions = input.questions.to_readonly_slice { |question| Question.new(addr, Term.of(question.name)) }
      group = Group.new(addr, scope, input.head, children.to_unsafe_readonly_slice!, questions, input.pairspart)
      Slice(Node).of(group)
    end

    # :nodoc:
    def situate(input : Prev::Ensemble, addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      unless body = input.children.first?
        return Slice(Node).empty
      end

      subargq = Deque(Node).new
      args = input.children.rest
      args.each { |arg| subargq.concat(situate(arg, addr, scope, argq)) }
      situate(body, addr, scope, subargq)
    end

    # :nodoc:
    def situate(input : Prev::Thunk, addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      summary = ViSummary.of(input.successor)
      unless summary.has_ensemble? || summary.has_site?
        return Slice(Node).of(Thunk.new(addr, scope, Prev.unwrap(input)))
      end

      situate(Prev.unwrap(input), addr, scope, argq)
    end

    # :nodoc:
    def situate(input : ViAddrSeq(Prev::Node), addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      situate(input.successor, D7::NodeAddr.concat(addr, input.offset, input.addr), scope, argq)
    end

    # :nodoc:
    def situate(input : ViScopeStep(Prev::Node), addr : D7::NodeAddr, scope : Slice(Term), argq : Deque(Node)) : Slice(Node)
      situate(input.successor, addr, scope.append(input.key), argq)
    end

    # The situate pass subtracts Ensembles and Sites.
    def situate(roots : Slice(Prev::Node)) : Slice(Node)
      results = Pf::Kit.stack_array(Node, 4)
      roots.each do |root|
        argq = Deque(Node).new
        results.concat(situate(root, D7::NodeAddr.empty, Slice(Term).empty, argq))
      end
      results.to_unsafe_readonly_slice!
    end

    # :nodoc:
    def window_markup(input : Leaf) : {Term::Rep, Slice(Question)}
      # Fast path
      if input.questions.empty?
        return Term.rep(input.node), Slice(Question).empty
      end

      # (p "Hello World" ?w: _)
      assert dict = input.node.as_d?

      # Replace question pair values with node addr so that we can reference back
      # from Scenery::Scene to the MxRack node.
      dict = dict.transaction do |commit|
        input.questions.each do |question|
          commit.with(question.key, input.addr)
        end
      end

      {Term.rep_of(dict), input.questions}
    end

    # :nodoc:
    def window_markup(input : Hitarea) : {Term::Rep, Slice(Question)}
      questions = Slice(Question).empty
      {Term.rep(Term.of(:hitarea, input.addr)), questions}
    end

    # :nodoc:
    def window_markup(input : Group) : {Term::Rep, Slice(Question)}
      case input.head
      when Term.of(:window)
        # Ignore nested windows.
        return Term.rep, Slice(Question).empty
      when Term.of(:automaton)
        # All windows below automaton are virtual, meaning their questions belong
        # to the system window. However their markup should be ignored!
        return Term.rep, questions(input)
      end

      # Accumulate questions.
      questions = input.questions

      markup = input.pairspart.transaction do |commit|
        # Replace question pair values with node addr so that we can reference back
        # from Scenery::Scene to the MxRack node.
        questions.each do |question|
          commit.with(question.key, input.addr)
        end

        commit << input.head
        input.children.each do |child|
          child_rep, child_questions = window_markup(child)
          commit.concat(child_rep)
          questions += child_questions
        end
      end

      {Term.rep_of(markup), questions}
    end

    # :nodoc:
    def window_markup(input : Thunk) : {Term::Rep, Slice(Question)}
      window_markup(unwrap(input))
    end

    def window_root_markup(input : Group) : {Term, Slice(Question)}
      assert input.head == Term.of(:window)

      # Accumulate questions.
      questions = Slice(Question).empty

      markup = input.pairspart.transaction do |commit|
        commit << input.head
        input.children.each do |child|
          child_rep, child_questions = window_markup(child)
          commit.concat(child_rep)
          questions += child_questions
        end
      end

      {Term.of(markup), questions}
    end

    # :nodoc:
    def each_window_group(input : Leaf | Hitarea, sink) : Nil
    end

    # :nodoc:
    def each_window_group(input : Group, sink) : Nil
      return unless input.summary.has_window?

      if input.head == Term.of(:window)
        sink.call(input)
      end

      input.children.each do |child|
        each_window_group(child, sink)
      end
    end

    # :nodoc:
    def each_window_group(input : Prev::Thunk | Thunk, sink) : Nil
      each_window_group(unwrap(input), sink)
    end

    def each_window_group(roots : Slice(Node), &fn : Group ->) : Nil
      roots.each { |root| each_window_group(root, fn) }
    end

    # :nodoc:
    def questions(sink, node : Leaf) : Nil
      sink.concat(node.questions)
    end

    # :nodoc:
    def questions(sink, node : Hitarea) : Nil
    end

    # :nodoc:
    def questions(sink, node : Group) : Nil
      return unless node.summary.has_question?

      sink.concat(node.questions)

      node.children.each do |child|
        questions(sink, child)
      end
    end

    # :nodoc:
    def questions(sink, node : Prev::Thunk | Thunk) : Nil
      questions(sink, unwrap(node))
    end

    def questions(node : Node) : Slice(Question)
      sink = Pf::Kit.stack_array(Question)
      questions(sink, node)
      sink.to_unsafe_readonly_slice!
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : Prev::Leaf) : Node
      questions = node.questions.to_readonly_slice { |question| Question.new(addr, Term.of(question.name)) }
      Leaf.new(addr, node.node, questions)
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : Prev::Hitarea) : Node
      Hitarea.new(addr)
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : Prev::Ensemble | Prev::Site) : Node
      raise TypeCastError.new
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : Prev::Thunk) : Node
      unwrap(addr, scope, Prev.unwrap(node))
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : Prev::Group) : Node
      children = node.children.to_readonly_slice { |child| Thunk.new(addr, scope, child).as(Node) }
      questions = node.questions.to_readonly_slice { |question| Question.new(addr, Term.of(question.name)) }
      Group.new(addr, scope, node.head, children, questions, node.pairspart)
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : ViAddrSeq(Prev::Node)) : Node
      unwrap(D7::NodeAddr.concat(addr, node.offset, node.addr), scope, node.successor)
    end

    # :nodoc:
    def unwrap(addr : D7::NodeAddr, scope : Slice(Term), node : ViScopeStep(Prev::Node)) : Node
      unwrap(addr, scope.append(node.key), node.successor)
    end

    def unwrap(node : Thunk) : Node
      unwrap(node.addr, node.scope, node.successor)
    end

    def distill(roots : Slice(Node)) : Term
      if root = roots.single?
        visuals, _ = window_markup(root)
        return Term.collapse(visuals)
      end

      result = Term::Dict.build do |commit|
        commit << :box

        roots.each do |root|
          visuals, _ = window_markup(root)
          commit << Term.collapse(visuals)
        end
      end

      Term.of(result)
    end
  end

  defrecord StagingWindow,
    addr : D7::NodeAddr,
    spec : WindowSpec,
    scenery : Term,
    questions : Slice(Question),
    copying: true

  # *epoch* is used for cache invalidation. More specifically, it must be incremented
  # on every change to *microfold*.
  defrecord WindowingSetup,
    cache : ViRecognized::RecognizeCache,
    microfold : Microfold::Codex,
    epoch : UInt64,
    perf : Perf

  def windows(setup : WindowingSetup, scope : Slice(Term), circuit : D7::ParseTree, hg : D7::Hypergraph, interactive : Bool) : Array(Window)
    components = setup.perf.stage("Find components") do
      ViRecognized.components(circuit)
    end

    recognized = setup.perf.stage("Recognize") do
      ViRecognized.recognize(setup, components, circuit)
    end

    instance = setup.perf.stage("Instantiate") do
      ViInstantiated.instantiate(hg, recognized)
    end

    situated = setup.perf.stage("Situate") do
      ViSituated.situate(instance)
    end

    staging = Pf::Kit.stack_array(StagingWindow)

    setup.perf.stage("Microfold.render of windows") do
      ViSituated.each_window_group(situated) do |window_group|
        visuals, questions = ViSituated.window_root_markup(window_group)
        scenery = Microfold.pooled_render(setup.microfold, visuals).unwrap
        next unless window_spec = window_spec?(scenery)

        window_spec = window_spec.copy_with(key: Term.of(scope + window_group.scope, window_spec.key))
        staging << StagingWindow.new(window_group.addr, window_spec, scenery, questions)
      end
    end

    # Key collisions, as in:
    #
    #   (window key: a)
    #   (window key: a)
    #
    # ... are resolved by using the node address. Though not ideal, it does
    # cover many "tricky" changes such as creation of deeper windows and so on,
    # without losing identity. Only if you move the window itself or any of its
    # parents would the identity change, which is arguably as good as we can get
    # without assigning windows random unique ids. (TODO: We should probably do that
    # as an opt-in, though, e.g. `key: random` or something like that which should
    # rewrite to key: "UUID" or something like that before we even have a chance to
    # look at the window).
    if staging.size > 1
      keys = staging.to_bag(&.spec.key)

      staging.map! do |window|
        if keys.count(window.spec.key) == 1
          next window
        end

        spec1 = window.spec.copy_with(key: Term.of(window.addr))
        window.copy_with(spec: spec1)
      end
    end

    staging.map do |window|
      _, window_tree = D7.follow(hg.tree, window.addr)
      assert window_tree.is_a?(D7::GroupNode)
      window_node = WindowNode.new(window.addr, window_tree)

      Window.new(window.addr,
        window.scenery,
        interactive ? inputs(window_node) : Slice(Input).empty,
        interactive ? mice(window_node) : Slice(Mouse).empty,
        interactive ? mouseareas(window_node) : Slice(MouseArea).empty,
        window.questions.to_a, # ?!
        window.spec,
      )
    end
  end

  def windows(setup : WindowingSetup, scope : Slice(Term), circuit : D7::ParseTree, interactive : Bool) : Array(Window)
    windows = [] of Window

    hg = D7::Hypergraph.new(circuit)
    Rack::Prepass.call(hg) do |hg| # shadow
      windows = windows(setup, scope, circuit, hg, interactive)
    end

    windows
  end

  defrecord Question, addr : D7::NodeAddr, key : Term
  defrecord Answer, addr : D7::NodeAddr, key : Term, value : Term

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

      # Remember that we store the address in values of ?k: v_ pairs. Basically for
      # any visual node that made it all the way here, that still has a ?-key, we
      # know the value is an address; an analysis of `visualize` would show that.
      # (Or... umm... I hope it would.)
      next unless value = value.as_itemsonly_d?
      next unless addr = D7::NodeAddr.new?(value)

      answer = reply?(node, box, vbox, key) || Term.of(:_)
      answers << Answer.new(addr, key, answer)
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

  alias AnswerMap = Hash({D7::NodeAddr, Term}, Term)

  def answer_map(scene : Scenery::Scene) : AnswerMap
    # Convert OriginBox -> Box.
    box = scene.box.translate(Scenery::Point[0, 0])
    answers = answers(scene.root.node, box, scene.vbox)
    answers.to_h { |answer| { {answer.addr, answer.key}, answer.value } }
  end

  # Performs focus exchange on each window in *windows*. Returns the modified *windows*,
  # followed by zero or more adjustments to the draft.
  def focus_exchange(windows : Array(Window)) : {Array(Window), Slice(Adjustment)}
    adjustments = Pf::Kit.stack_array(Adjustment)
    assignments = Pf::Kit.stack_array({Int32, Int32, InputFocus}, 4)

    windows.each_with_index do |window, window_index|
      wanted = false
      seized = false
      window.inputs.each do |input|
        if input.focus.seized?
          seized = true
          break
        end
        if input.focus.wanted?
          wanted = true
        end
      end

      if seized
        window.inputs.each_with_index do |input, input_index|
          next unless input.focus.active?

          adjustments << AdjustInputBlur.new(input.addr)
          assignments << {window_index, input_index, InputFocus::Inactive}
        end
      end

      next unless wanted

      window.inputs.each_with_index do |input, input_index|
        if input.focus.active?
          adjustments << AdjustInputBlur.new(input.addr)
          assignments << {window_index, input_index, InputFocus::Inactive}
          next
        end

        if input.focus.wanted?
          adjustments << AdjustInputFocus.new(input.addr)
          assignments << {window_index, input_index, InputFocus::Active}
          next
        end
      end
    end

    if assignments.empty?
      return windows, adjustments.to_unsafe_readonly_slice! # Unchanged
    end

    windows = windows.map_with_index do |window, window_index|
      unless assignments.any? { |(candidate_window_index, _, _)| candidate_window_index == window_index }
        next window
      end

      inputs = window.inputs.map_with_index do |input, input_index|
        assignments.each do |(candidate_window_index, candidate_input_index, focus)|
          next unless candidate_window_index == window_index
          next unless candidate_input_index == input_index

          input = input.copy_with(focus: focus)
        end

        input
      end

      window.copy_with(inputs: inputs)
    end

    {windows, adjustments.to_unsafe_readonly_slice!}
  end

  private def hit(window : Window, session : WindowSession) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment)

    # If there is no scene this means the user cannot see anything yet, so
    # calculating hits makes no sense.
    unless scene = session.scene?
      return adjustments.to_unsafe_readonly_slice!
    end

    session.each_mouse_position do |mouse_id, mouse_point|
      # NOTE: We use the single-click query to get all nodes that were hit. Using
      # point query here would only get the topmost one. But we want to handle
      # occlusion ourselves to support `opacity: _` in mouseareas!
      hit_query = Scenery::HitQuery.new(mouse_point, mouse_point, :single)
      hit_tree = Scenery.hit(scene, hit_query)

      text_aims = Textoscope.text_aims(scene.root.node, scene.box.translate(Scenery::Point[0, 0]), hit_tree)
      text_aims.each do |text_aim|
        next unless text_aim.is_a?(Textoscope::QualifiedTextAim)

        adjustments << AdjustQuestion.new(text_aim.addr, Term.of(:"?aim"), text_aim.description)
      end

      hit_mouseareas = hit_mouseareas_root(window.mouseareas, hit_tree)

      mouse_captured = false

      if session.mouse_pressed?(mouse_id)
        window.mouseareas.each do |mousearea|
          next unless mousearea.flags.wants_position_always? || (mousearea.flags.wants_position_drag? && session.mouse_pressed?(mouse_id))
          next unless mouse = mousearea.mice.find { |candidate| candidate.id == mouse_id }

          # Back-to-front.
          hit_row = hit_mouseareas.last?
          if hit_row && hit_row.mousearea.addr == mousearea.addr
            hit_point = hit_row.point
          end

          hit_abs = Scenery::Point[0, 0]
          if row = Scenery.hitarea?(scene.root.node, scene.box.translate(Scenery::Point[0, 0]), Term.of(mousearea.addr))
            _, hit_box = row
            hit_abs = mouse_point - hit_box.bounds.tl
          end

          adjustments << AdjustMouseareaPosition.new(mousearea.addr, mouse.key, hit_abs, hit_point)

          mouse_captured = true
        end
      end

      next if mouse_captured

      # The mouse must join mouseareas it hit.
      hit_mouseareas.each do |hit|
        mouse = hit.mousearea.mice.find { |candidate| candidate.id == mouse_id }
        if mouse.nil?
          # A new mouse entered the mousearea.
          mouse = session.mouse_model(mouse_id)
          adjustments << AdjustMouseareaShowMouse.new(hit.mousearea.addr, mouse)
          next
        end

        next unless hit.mousearea.flags.wants_position_always? || (hit.mousearea.flags.wants_position_drag? && session.mouse_pressed?(mouse_id))

        adjustments << AdjustMouseareaDelta.new(hit.mousearea.addr, mouse.key, hit.point)
      end

      # The mouse must leave all mouseareas it did not hit.
      window.mouseareas.each do |mousearea|
        next if hit_mouseareas.any? { |hit| mousearea.addr == hit.mousearea.addr }
        next unless mouse = mousearea.mice.find { |candidate| candidate.id == mouse_id }

        adjustments << AdjustMouseareaHideMouse.new(mousearea.addr, mouse.key)
      end
    end

    adjustments.to_unsafe_readonly_slice!
  end

  private def process(window : Window, message : WindowSizeChanged) : Slice(Adjustment)
    unless window.spec.flags.wants_size?
      return Slice(Adjustment).empty
    end

    Slice(Adjustment).of(AdjustWindowSize.new(window.addr, message.width, message.height))
  end

  private def process(window : Window, message : WindowFocusChanged) : Slice(Adjustment)
    unless window.spec.flags.wants_focus?
      return Slice(Adjustment).empty
    end

    Slice(Adjustment).of(AdjustWindowFocus.new(window.addr, message.focus))
  end

  private def process(window : Window, message : WindowHoverChanged) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment)

    if window.spec.flags.wants_hover?
      adjustments << AdjustWindowHover.new(window.addr, message.hover)
    end

    if message.hover
      return adjustments.to_unsafe_readonly_slice!
    end

    # Window was UNhovered

    window.mouseareas.each do |mousearea|
      next if mousearea.mice.empty?

      # When the OS tells us that the mouse has left the window, this necessarily
      # means there are no mice over the window, nor are there any mice "captured"
      # by the window, so there's no drag either. Therefore it is safe for us to
      # clear all mouseareas.
      adjustments << AdjustMouseareaClear.new(mousearea.addr)
    end

    adjustments.to_unsafe_readonly_slice!
  end

  private def process(window : Window, message : WindowFormChanged) : Slice(Adjustment)
    unless window.spec.flags.wants_form?
      return Slice(Adjustment).empty
    end

    Slice(Adjustment).of(AdjustWindowForm.new(window.addr, message.form))
  end

  private def process(window : Window, message : MouseMoved) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment, 4)

    window.mice.each do |mouse|
      next unless mouse.id?.in?(nil, message.mouse_id)
      next unless mouse.flags.wants_position_always?

      adjustments << AdjustMousePosition.new(mouse.addr, Scenery::Point[message.x, message.y])
    end

    adjustments.to_unsafe_readonly_slice!
  end

  private def process(window : Window, message : MouseDragged) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment)

    window.mice.each do |mouse|
      next unless mouse.id?.in?(nil, message.mouse_id)
      next unless mouse.flags.wants_position_drag?

      adjustments << AdjustMousePosition.new(mouse.addr, Scenery::Point[message.x, message.y])
    end

    adjustments.to_unsafe_readonly_slice!
  end

  private def process(window : Window, message : MouseButtonPressed) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment)

    window.mice.each do |mouse|
      next unless mouse.id?.in?(nil, message.mouse_id)

      adjustments << AdjustMousePress.new(mouse.addr, message.button, message.clicks)
    end

    window.mouseareas.each do |mousearea|
      next unless mouse = mousearea.mice.find { |candidate| candidate.id == message.mouse_id }

      adjustments << AdjustMouseareaPress.new(mousearea.addr, mouse.key, message.button, message.clicks)
    end

    adjustments.to_unsafe_readonly_slice!
  end

  private def process(window : Window, message : MouseButtonReleased) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment)

    window.mice.each do |mouse|
      next unless mouse.id?.in?(nil, message.mouse_id)

      adjustments << AdjustMouseRelease.new(mouse.addr, message.button)
    end

    window.mouseareas.each do |mousearea|
      next unless mouse = mousearea.mice.find { |candidate| candidate.id == message.mouse_id }

      reset_delta = mousearea.flags.wants_position_drag?
      adjustments << AdjustMouseareaRelease.new(mousearea.addr, mouse.key, message.button, reset_delta)
    end

    adjustments.to_unsafe_readonly_slice!
  end

  private def process(window : Window, message : KeyboardMessage) : Slice(Adjustment)
    adjustments = Pf::Kit.stack_array(Adjustment)

    # When an input is unfocused (donor input), it does not make sense to
    # send it Tab or S-Tab or other focus control key; nor does it make
    # sense to send the key to the focus recipient. So we remember both focus
    # donors and recipients, and skip them when we unify keys.
    inputs_focused_or_unfocused = Set(D7::NodeAddr).new

    pass do
      next unless message.is_a?(RunePressed)

      case message.rune
      when Term.of(:key, :tab)
        next if window.inputs.any?(&.focus.seized?)

        if window.inputs.none?(&.focus.active?)
          # Focus first inactive input.
          window.inputs.each do |input|
            next unless input.focus.inactive?

            adjustments << AdjustInputFocus.new(input.addr)
            inputs_focused_or_unfocused << input.addr
            break
          end
        else
          # Focus next input.
          focusable = window.inputs.select { |input| input.focus.active? || input.focus.inactive? }
          focusable.each_with_index do |input, input_index|
            if input.focus.active?
              # On Tab, active inputs make themselves inactive and clear themselves
              # (becoming focus donors).
              adjustments << AdjustInputBlur.new(input.addr)
              inputs_focused_or_unfocused << input.addr
            elsif input.focus.inactive?
              prev_input = focusable[(input_index - 1) % focusable.size]
              next unless prev_input.focus.active?

              # On Tab, inactive inputs preceded by (with wraparound) active inputs
              # make themselves active (becoming focus recipients).
              adjustments << AdjustInputFocus.new(input.addr)
              inputs_focused_or_unfocused << input.addr
            end
          end
        end
      when Term.of(:key, :tab, shift: true)
        next if window.inputs.any?(&.focus.seized?)

        if window.inputs.none?(&.focus.active?)
          # Focus last inactive input.
          (0...window.inputs.size).reverse_each do |input_index|
            input = window.inputs[input_index]
            next unless input.focus.inactive?

            adjustments << AdjustInputFocus.new(input.addr)
            inputs_focused_or_unfocused << input.addr
            break
          end
        else
          # Focus previous input.
          focusable = window.inputs.select { |input| input.focus.active? || input.focus.inactive? }
          focusable.each_with_index do |input, input_index|
            if input.focus.active?
              # On S-Tab, active inputs make themselves inactive and clear themselves
              # (becoming focus donors).
              adjustments << AdjustInputBlur.new(input.addr)
              inputs_focused_or_unfocused << input.addr
            elsif input.focus.inactive?
              next_input = focusable[(input_index + 1) % focusable.size]
              next unless next_input.focus.active?

              # On S-Tab, inactive inputs followed by (with wraparound) active inputs
              # make themselves active (becoming focus recipients).
              adjustments << AdjustInputFocus.new(input.addr)
              inputs_focused_or_unfocused << input.addr
            end
          end
        end
      when Term.of(:key, :escape)
        next unless window.inputs.none?(&.focus.seized?)

        window.inputs.each_with_index do |input, input_index|
          next unless input.focus.active?

          adjustments << AdjustInputBlur.new(input.addr)
          inputs_focused_or_unfocused << input.addr
        end
      end
    end

    # Unify message against active inputs.
    window.inputs.each do |input|
      next unless input.focus.should_receive_keys?
      next if input.addr.in?(inputs_focused_or_unfocused)

      case {input, message}
      when {KeyboardInput, KeyPressed}
        adjustments << AdjustInputPress.new(input.addr, message.key)
      when {KeyboardInput, KeyReleased}
        next unless input_key = input.keys.find { |candidate_key| candidate_key.repr == message.key }

        adjustments << AdjustInputRelease.new(input.addr, input_key.index)
      when {RuneInput, RunePressed}
        adjustments << AdjustInputPress.new(input.addr, message.rune)
      when {RuneInput, RuneReleased}
        next unless input_key = input.keys.find { |candidate_key| Term.of(candidate_key.repr.itemspart) == message.rune }

        adjustments << AdjustInputRelease.new(input.addr, input_key.index)
      end
    end

    adjustments.to_unsafe_readonly_slice!
  end
end
