require "benchmark"
require "./src/wirewright"

# - `parity` node should probably be implemented (or have a complementary part) in
#   Hypergraph#places(). We want sensors and other things to respect it just like they
#   will respect alias and part. Basically we want the "head" part of arity there (the one
#   that rejects transactions). We'd also like to reuse it somehow in the implementation of
#   Parity itself (i.e. the backsys stuff).
#
# - Test interaction of surfaces with `parity`
# - Write docs for surfaces.
# - Write docs for `rack.parity`.
#
# --- Finalize implementation of Rack ---
#
# - (hard) harmony: resource
# - (hard) harmony: path...reading, path...report
# - (hard) harmony: db
#
# Remove `rack.schema` for simplicity, it isn't used anywhere and is barely tested. We can
# always add it later if we actually need it. Instead, introduce `rawjson` and `jsonp`
# formats. We should also have `xml`, `html`.
#
# - (boring) harmony: server
# - (boring) harmony: client
#
# --- Work on getting all Rack tests to pass ---
#
# - Think about running assembler and tspace stuff during repair(), because,
#   in a sense, they *are* doing repair...
#
# --- Work on getting self-hosted MuSoma to fully run. ---
#
# --- Optimization ---
#
# - (med) use finger tree with Summary instead of children : Slice(Node) in NodeFanout.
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

seed = ML.document(<<-WWML)
(sensor (journal local ±n))
(node @y (appearance local 200))
(node @x (appearance local 100))
(node @z (appearance local 300))
;(delay 1 (appearance local 400))
;(delay 2 (discard @x))
;(delay 3 (discard @y))
;(delay 4 (discard @z))
WWML

sim = Rack::Simulator.new(:subframes)
world = seed
puts ML.display(world)
gets
loop do
  world, effect = sim.blocking_next(world)

  case effect
  in Rack::Simulator::Display
    puts ML.display(effect.frame)
    gets
  in Rack::Simulator::Halt
    break
  end
end

# MxRack.run
