require "./src/wirewright"
require "benchmark"

# txns = [] of Q::Txn

# txns << Q.txn(
#   Q.replace(1u32, Term.of(:+, 1, 2)),
#   Q.replace(1u32, Term.of(:*, 3, 4)),
#   Q.replace(2u32, Term.of(:/, 5, 6)),
# )

# txns << Q.txn(
#   Q.replace(1u32, Term.of(:+, 1, 3)),
#   Q.replace(1u32, Term.of(:*, 10, 20)),
#   Q.replace(2u32, Term.of(:/, 100, 200)),
# )

# pp! Q.flatten(txns)

# {% skip_file %}

# - Think about running assembler during repair() because, in a sense, it *is* doing repair...
# - Try running all rack tests we can, fix bugs
#     rack-future failures: 36 35 30 19 11 10 9 | 25 20 13 11 2 [preliminary] | 7 11 | 71 35 29 2 [preliminary]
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
# - (med) use finger tree with Summary instead of children : Slice(Node) in NodeFanout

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
