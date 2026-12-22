require "benchmark"
require "./src/wirewright"

# - (med) Move `parser` node to WorldBoard (ParserEntity)
# - (med) Move `rewriter` node to WorldBoard (RewriterEntity)
#
# Remove `rack.schema` for simplicity, it isn't used anywhere and is barely tested. We can
# always add it later if we actually need it. Instead, introduce `rawjson` and `jsonp`
# formats. We should also have `xml`, `html`.
#
# - (very hard) server
# - (very hard) client
#
# - Write docs for surfaces.
# - Write docs for `rack.parity`.
#
# --- Finalize implementation of Rack ---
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

# signal = BlockingSignal.new
# wb = Worldboard.new(signal)
# epoch = 0u64

# loop do
#   wb.step do |access|
#     uri = URI.parse("sqlite3:///tmp/demo.db")
#     stmt = ML.term(%{(exec "create table if not exists people (name string, age int)")})
#     unless fs = access.single?(Worldboard::FsEntity)
#       access.spawn(Worldboard::FsEntity)
#       next
#     end

#     # unless sent = access.single?(Worldboard::DatabaseStmtEntity, db: db.id, stmt: stmt)
#     #   # cancel = Sync::Future(WaitGroup).new
#     #   access.spawn(Worldboard::DatabaseStmtEntity, db.id, stmt) # , cancel)
#     #   db.send(stmt)                                             # , cancel)
#     #   next
#     # end
#     pp! fs
#     # access.spawn(Worldboard::DatabaseStmtEntity, uri, stmt)
#   end
#   epoch = signal.wait(epoch)
# end

# {% skip_file %}

# seed = ML.document(<<-WWML)
# (cell @in (exec "create table if not exists people (name string, age int)"))
# (cell @out)
# (db (@in -> "sqlite3:///tmp/demo.db" -> @out))
# WWML
seed = ML.document(File.read("/tmp/seed.wwml"))

sim = Rack::Simulator.new(:subframes)
world = seed
puts ML.display(world)
# gets
loop do
  world, effect = sim.blocking_next(world)

  case effect
  in Rack::Simulator::Display
    puts ML.display(effect.frame)
    # gets
  in Rack::Simulator::Halt
    break
  end
end

puts "Shutdown"
sim.shutdown

# MxRack.run
