require "./src/wirewright"
require "benchmark"

# TODO: add test:
#   (cell (space @data) {x: 100, y: 200})
#   (part (@data @x) {¦ ±x})
#   (backsys @data {¦ ±y} <> {y: ^(* y 2)})
#   (backsys @x ±n <> {n: ^(+ n 1)})
#   (changes (async @data limit: 3))
#   (changes (async @x limit: 3))
#
# TODO: add test:
#   (part (@workspace @people) {¦ people_})
#   (part (@people @jane) ⟨jane←{¦ name: "Jane"}⟩)
#   (part (@jane @age) {¦ ±age})
#   (backsys @age ±n <> {n: ^(+ n 1)})
#   (backsys @jane {¦ busy_} <> {(busy): ()})
#
#   (part (@people @busy) ⟨{¦ -busy_}⟩°)
#   (backsys {@:busy}
#     {¦ -busy_} <> {busy: true})
#
#   (cell (space @workspace)
#     {people:
#       ({name: "Jane", age: 25}
#        {name: "John", age: 30}
#        {name: "Barbara", age: 35})})
#
#   (changes (async @age))
#   (changes (async @jane))
#   (changes (async @people))
#   (changes (async @workspace))
#
# TODO: add test:
#   (form @xf
#     (outlet @x 100)
#     (outlet @y 200)
#     (outlet @z 300)
#     (field @foo 100)
#     (field @bar 200))
#
#   (reading @xf)
#   (backsys @xf
#     [±n _ _] <> {n: ^(+ n 1)}
#     [_ m_ _] <> {(m): ()}
#     [_ `m _] <> {m: 200}
#     {¦ ±foo} <> {foo: ^(+ foo 1)}
#     {¦ bar_} <> {(bar): ()}
#     (±n _* ⍊ -bar_) <> {bar: ^n})
#
# TODO: add test:
#   (form @xf
#     (outlet @x)
#     (outlet @y)
#     (outlet @z))
#
#   (cell @xs (1 2 3))
#   (feed (@xs back) (@xf front)) ;; clogs, vs. @xf back, which must work
#
# TODO: add test:
#  (form @xf
#    (group
#      (outlet @x)
#      (outlet (readonly (space @y))))
#    (outlet @z))
#
#  (cell @xs (1 2 3))
#  (feed (@xs front) (@xf back))
#  ;; Right now this clogs at the readonly outlet. I don't know how this should
#  ;; behave. Clogging seems fine.
#
# TODO: add test:
#   (form (space @xf)
#     (field @x 100)
#     (field @y 200))
#
#   (part (@xf @x) {¦ ±x})
#   (part (@xf @y) {¦ ±y})
#   (discard @x)
#   (discard @y)
#
# TODO: add to tests:
#   (cell @tasks (1 x y 2 3 z))
#   (cell @amount 1)
#   (supervisor (@tasks @task ±n - @pool {:@amount})
#     (backsys
#       {¦ ±task ±amount} <> {task: ^(+ task amount)}))
#   (nodes @pool
#     a
#     b
#     c)
#
# TODO: add to tests:
#   (cell @x 100)
#   (feed @x @xf)
#   (form @xf
#     (outlet @x))
#   (reading @xf)
#
# TODO: add to tests
#   (form @xf
#     (field @x 100)
#     (field @y 200))
#   (changes (sync @xf limit: 3))
#   (backsys @xf
#     {¦ ±x} <> {x: ^(+ x 1)}
#     {¦ ±y} <> {y: ^(- y 1)})
#
# TODO: add to tests:
#   (form @xf
#     (field @x 100)
#     (field @y 200))
#   (changes (sync @xf limit: 3))
#   (backsys @xf
#     {¦ ±x} <> {x: ^(+ x 1)}
#     {¦ ±y} <> {y: ^(- y 1)})
#
# TODO: add to tests:
#  (form @xf
#    (field @x 100)
#    (field @y 200))
#  (node (@change (changes _ change_ _*))
#    (changes (sync @xf limit: 3)))
#  (backsys @xf
#    {¦ ±x} <> {x: ^(+ x 1)}
#    {¦ ±y} <> {y: ^(- y 1)})
#  (discard @change)
#
# TODO: add test:
#  (Button @x_ msg_)
# => (component {@:x}
#         (cell @foo 100)
#         (cell @bar 200)
#         (template ^msg)
#         (group
#           (template ^a)
#           (template ^msg)
#           (template ^msg ^msg)))
#
#  (node @mod
#    (module {}
#      X => 100))
#
#  (backsys @mod
#    M←(module _ rule_) <> {M: ^rule}
#    M←(rule _ _) <> {M: (module {} ^M)})
#
#  Y => 200
#  (Z a_) => (slot A)
#
#  (slot X)
#  (slot Y)
#  (slot A)
#  (slot B)
#  ($Z 100)
#  ($Button @foo 100)
#   library:
#  A => 100
#  B => 200
#
# TODO: add test:
# (cell @x 100)
# (cell @y)
# (group
#   (backsys {@:x, @:y}
#     {¦ x_ ⋮y} <> {y: ^x}))
# (delay 1000 x)
#
# TODO: add test:
# (reading @count-parent)
# (module {@count: @count-parent}
#   (cell @count 0))

# - Try running all rack tests we can, fix bugs
#     rack-future failures: 36 35 30 19 11 10 9
#
# - There's a critical failure in the implementation of `part`. I've failed
#   to capture the "tree" nature of parts. Instead, parts are currently independent
#   "strands" or "paths" that propose competing modifications to the same root. This
#   causes either an unspecified modification to win (if the same node, e.g. backsys,
#   proposed both modifications), or it causes conflicts (if different nodes proposed
#   the values). This shouldn't happen. Parts ultimately form trees. Parent nodes
#   must be aware of all of their children, and "merge" their proposed changes up, and
#   ultimately the root must "absorb" changes from all of its children. There is currently
#   no way to fix this blunder of mine easily.
#      However, there seems to be one medium-difficulty way to solve this.
#      Patch tables can start accepting {NodeId, M1::TraceList} keys or smth. beside
#      NodeId keys. We can then (somehow) resolve these during/before merging.
#      This seems to be a path worth exploring. However, I'm not sure how easy
#      it'd be to merge things this way, and so on. Maybe better ways exist. I certainly
#      want to avoid prepasses -- they raise many ugly ordering and patch merging
#      questions and are ideally implemented as fixpoint rewrites of the tree, which
#      is basically bringing in even more complexity. There must be a better way!!!
#         ? parts replaced by something (e.g. a special kind of cell, maybe PartCell, idk,
#           with backreference to Part?)
#         -> then walk starting from root cells, avoiding cycles, recursively, merging
#            through backmaps on unwind?
#
# - Add tests from above
#
# --- Try to implement MxRack on top of NeoRack. I'm especially interested in Automaton
#     since it's the buggiest part of the current MxRack impl. See if there's a way to
#     improve anything. How to implement/step() nested automata? How to deliver events
#     to them? How to consume them during Automaton step? How to put the circuit in the loop? ---
#       idea: automata have two node children: present : Node? and draft : Node. Evolution must
#       descend into draft : Node, whereas window stuff should descend into present || draft.
#       idea: hitareas must not be identified by nodeaddrs because then automata are out. Instead
#       we can use Slice(Term) or smth. for now.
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
# - (hard) harmony: server
# - (hard) harmony: client
#
# --- all of Rack complete, all examples and tests should run ---
#
# - (med) use finger tree with Summary instead of children : Slice(Node) in Fanout

seed = ML.document(<<-'WWML')
(part (@xs @x)
  {| xs: (x_ _*) -x: >x} <> {>x: ^x} ;; |
  {| xs_ x} <> {(xs): ()}) ;; |
(backsys @x ±n <> {n: ^(+ n 1)})
(cell @xs (1 2 3))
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
