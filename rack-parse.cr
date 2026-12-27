require "benchmark"
require "./src/wirewright"

# - implement stream client using overview
# - implement handoff client
#   Rack-level backpressure on message delivery
#   how to reuse most stuff?
#
# - (very hard) server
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

module ::Ww::Rack::Net
  # Implementation of the `rack.server` (network server) node.
  class Server
    include IGnd

    getter original : Term
    getter pool : Term
    getter decoder : Format::Decoder
    getter transport : Transport
    getter encoder : Format::Encoder
    getter template : Term::Dict

    def initialize(@original, @pool, @decoder, @transport, @encoder, @template)
    end

    def self.signature : NodeSignature
      NodeSignature::SigNetServer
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
end

class ::Ww::Rack::Worldboard
  alias SocketConn = TcpConn | UnixConn | WsConn | WssConn

  defrecord TcpConn, host : String, port : UInt16
  defrecord UnixConn, path : NormalPath
  defrecord WsConn, host : String, port : UInt16, path : String
  defrecord WssConn, host : String, port : UInt16, path : String

  defrecord SocketSpec,
    conn : SocketConn,
    key : Term,
    renew : Bool,
    encoder : Net::Format::Encoder,
    decoder : Net::Format::Decoder

  struct Cooldown
    MIN_DURATION = 300.milliseconds
    MAX_DURATION = 30.seconds

    getter attempt : UInt32
    getter deadline : Time::Instant

    # :nodoc:
    def initialize(@attempt, @deadline)
    end

    def self.new(attempt : UInt32, rng : Random) : Cooldown
      exp = Math.min(MIN_DURATION*2**attempt, MAX_DURATION)
      now = Time.instant
      delay = exp * (0.5..1.0).sample(rng) # Jitter
      new(attempt + 1, now + delay)
    end

    def finished? : Bool
      now = Time.instant
      now < @deadline
    end
  end

  class StreamClientEntity
    Log = ::Log.for(self)

    alias ControlQueue = BlockingQueue(OutboundMessage | DismissMessage | RxMessage)

    defrecord OutboundMessage, term : Term

    alias RxMessage = RxStarted | RxStopped | RxCrashed | RxInboundAccepted | RxInboundRejected

    defrecord RxStarted
    defrecord RxInboundAccepted, term : Term
    defrecord RxInboundRejected, cause : Net::Format::DecodeError
    defrecord RxStopped, detail : String
    defrecord RxCrashed, cause : Exception

    getter id : EntityId
    getter spec : SocketSpec
    getter state : State

    alias State = Connecting | Cooldown | Up | Dn

    defrecord Connecting, attempt : UInt32
    defrecord Up
    defrecord Dn, detail : String

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @spec, attempt : UInt32)
      @rng = Random::PCG32.new # for backoff jitter
      @state = Connecting.new(attempt)
    end

    private def self.rxloop(queue : ControlQueue, format : Net::Format::Any, socket : Socket) : Nil
      Log.trace { "rxloop: started" }
      queue << RxStarted.new

      loop do
        begin
          eoi = NetFramer.decode?(socket, timeout: 3.seconds) do |src|
            begin
              term = format.decode(src)
              queue << RxInboundAccepted.new(term)
            rescue e : Net::Format::DecodeError
              queue << RxInboundRejected.new(e)
            end
          end
        rescue e : IO::TimeoutError
          Log.debug(exception: e) { "rxloop: decode timed out" }
        end

        break if eoi
      end

      queue << RxStopped.new("connection closed by the other side")
    rescue e : Exception
      Log.error(exception: e) { "rxloop: uncaught exception" }
      queue << RxCrashed.new(e)
    end

    private def self.rxloop(queue : ControlQueue, format : Net::Format::Any, socket : HTTP::WebSocket) : Nil
      Log.trace { "rxloop: started" }
      queue << RxStarted.new

      socket.on_message do |string|
        io = IO::Memory.new(string)
        begin
          term = format.decode(io)
          queue << RxInboundAccepted.new(term)
        rescue e : Net::Format::DecodeError
          queue << RxInboundRejected.new(e)
        end
      end

      socket.on_binary do |payload|
        io = IO::Memory.new(payload)
        begin
          term = format.decode(io)
          queue << RxInboundAccepted.new(term)
        rescue e : Net::Format::DecodeError
          queue << RxInboundRejected.new(e)
        end
      end

      socket.on_close do |code, detail|
        queue << RxStopped.new(detail.present? ? detail : "connection closed by the other side")
      end

      socket.run
    rescue e : Exception
      Log.error(exception: e) { "uncaught exception" }
      queue << RxCrashed.new(e)
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, spec : SocketSpec, observations : AtomicQueue) : Nil
      Log.trace { "#{id}: connect" }

      begin
        case conn = spec.conn
        in TcpConn
          socket = TCPSocket.new(conn.host, conn.port.to_i)
          socket.tcp_nodelay = true # Disable the Nagle's algorithm
        in UnixConn
          socket = UNIXSocket.new(conn.path.unwrap) # convert NormalPath -> Path
        in WsConn
          socket = HTTP::WebSocket.new(conn.host, conn.path, conn.port.to_i, tls: nil)
          # Disable the Nagle's algorithm on the underlying TCP socket.
          socket.nagle = false
        in WssConn
          tls_context = OpenSSL::SSL::Context::Client.new
          tls_context.verify_mode = OpenSSL::SSL::VerifyMode::PEER
          socket = HTTP::WebSocket.new(conn.host, conn.path, conn.port.to_i, tls: tls_context)
          socket.nagle = false
        end
      rescue e : Socket::ConnectError
        Log.trace(exception: e) { "#{id}: unavailable" }
        observations << ClientUnavailable.new(id)
        return
      rescue e : Exception
        Log.error(exception: e) { "#{id}: uncaught exception, down" }
        observations << ClientDn.new(id, e.message || "could not connect")
        return
      end

      observations << ClientUp.new(id)

      Log.debug { "#{id}: up" }

      rx = WaitGroup.new
      rx.spawn { rxloop(control, spec.decoder.format, socket) }

      begin
        loop do
          msg = control.shift
          Log.debug { "#{id}: #{msg}" }

          case msg
          in RxStarted
          in RxStopped, DismissMessage
            break
          in RxCrashed
            raise msg.cause
          in RxInboundAccepted
            observations << ClientInboundAccepted.new(id, msg.term)
          in RxInboundRejected
            observations << ClientInboundRejected.new(id, msg.cause)
          in OutboundMessage
            begin
              if socket.is_a?(HTTP::WebSocket)
                socket.stream do |dst|
                  spec.encoder.format.encode(dst, msg.term)
                end
              else
                NetFramer.encode(socket) do |dst|
                  spec.encoder.format.encode(dst, msg.term)
                end
              end
            rescue e : Net::Format::EncodeError
              observations << OutboundMessageRejected.new(id, msg.term, e)
            else
              observations << OutboundMessageAccepted.new(id, msg.term)
            end
          end
        end

        if spec.renew
          Log.trace { "#{id}: closed, renew=true, unavailable" }
          observations << ClientUnavailable.new(id)
        else
          Log.trace { "#{id}: closed, renew=true, down" }
          observations << ClientDn.new(id, "connection closed")
        end
      rescue e : IO::Error
        if spec.renew
          Log.trace { "#{id}: crashed, renew=true, unavailable" }
          observations << ClientUnavailable.new(id)
        else
          Log.trace { "#{id}: crashed, renew=true, down" }
          observations << ClientDn.new(id, e.message || "connection error")
        end
      rescue e : Exception
        Log.error(exception: e) { "#{id}: uncaught exception" }
        observations << ClientDn.new(id, e.message || "connection closed due to an implementation error")
      ensure
        # This should close the rxloop.
        socket.close rescue nil
        # Wait for it (or not if it's already closed or if it crashed).
        rx.wait
      end
    end

    def self.spawn(observations : AtomicQueue(Observation), spec : SocketSpec, attempt : UInt32 = 0u32) : StreamClientEntity
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) StreamClientEntity") do
        msgloop(id, control, spec, observations)
      end

      new(id, control, dismissal, spec, attempt)
    end

    def pending? : Bool
      true # Sockets can receive stuff at any moment
    end

    def deadline? : Time::Instant?
      @state.as?(Cooldown).try(&.deadline)
    end

    def turnover(observations : AtomicQueue) : Entity
      return self unless cooldown = @state.as?(Cooldown)
      return self unless cooldown.finished?

      StreamClientEntity.spawn(observations, @spec, cooldown.attempt + 1)
    end

    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def rewrite(observation : ClientUp) : Entity?
      unless @id == observation.id
        return self
      end

      @state = Up.new
      self
    end

    def rewrite(observation : ClientDn) : Entity?
      unless @id == observation.id
        return self
      end

      @state = Dn.new(observation.detail)
      self
    end

    def rewrite(observation : ClientUnavailable) : Entity?
      unless @id == observation.id
        return self
      end

      if connecting = @state.as?(Connecting)
        @state = Cooldown.new(connecting.attempt, @rng)
        return self
      end

      # Delete entity to restart.
      nil
    end

    def rewrite(observation : Observation) : Entity?
      self
    end

    def send(term : Term) : Nil
      @control << OutboundMessage.new(term)
    end
  end
end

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
