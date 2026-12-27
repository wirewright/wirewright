require "benchmark"
require "./src/wirewright"

# - implement handoff client
#   Instead of confirming receipt on RxInboundAccepted, we want to confirm it
#   only if our message makes it into the output queue. This way, we have proper
#   backpressure.
#
# - (very hard) server
# - Make sure server, socket tests run. Fix bugs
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

  abstract class ClientMachine
    include Entity

    alias ControlQueue = BlockingQueue(ControlMessage)
    alias ControlMessage = OutboundMessageBatch | DismissMessage | RxMessage

    defrecord OutboundMessageBatch, terms : Set(Term)

    alias RxMessage = RxStarted | RxStopped | RxCrashed | RxInboundAccepted |
                      RxInboundRejected | RxConfirmationReceived

    defrecord RxStarted
    defrecord RxInboundAccepted, term : Term
    defrecord RxInboundRejected, cause : Net::Format::DecodeError
    defrecord RxStopped, detail : String
    defrecord RxCrashed, cause : Exception
    defrecord RxConfirmationReceived, hexdigest : String

    alias State = Connecting | Cooldown | Up | Dn | Busy

    defrecord Connecting, attempt : UInt32
    defrecord Up
    defrecord Dn, detail : String
    defrecord Busy

    getter id : EntityId
    getter spec : SocketSpec

    @state : State

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @spec, attempt : UInt32)
      @rng = Random::PCG32.new # for backoff jitter
      @state = Connecting.new(attempt)
      @rejected_messages = Set(Term).new
    end

    def self.connect(conn : TcpConn)
      socket = TCPSocket.new(conn.host, conn.port.to_i)
      socket.tcp_nodelay = true # Disable the Nagle's algorithm
      socket
    end

    def self.connect(conn : UnixConn)
      UNIXSocket.new(conn.path.unwrap) # convert NormalPath -> Path
    end

    def self.connect(conn : WsConn)
      socket = HTTP::WebSocket.new(conn.host, conn.path, conn.port.to_i, tls: nil)
      # Disable the Nagle's algorithm on the underlying TCP socket.
      socket.nagle = false
      socket
    end

    def self.connect(conn : WssConn)
      tls_context = OpenSSL::SSL::Context::Client.new
      socket = HTTP::WebSocket.new(conn.host, conn.path, conn.port.to_i, tls: tls_context)
      socket.nagle = false
      socket
    end

    def self.send(socket : HTTP::WebSocket, & : IO ->)
      socket.stream { |io| yield io }
    end

    def self.send(socket : Socket, & : IO ->)
      NetFramer.encode(socket) { |io| yield io }
    end

    # Receive loop for a standard socket.
    def self.rxloop(queue : ControlQueue, socket : Socket, &fn : IO ->) : Nil
      queue << RxStarted.new

      loop do
        eoi = NetFramer.decode?(socket, timeout: 3.seconds, &fn)
        break if eoi
      end

      queue << RxStopped.new("connection closed by the other side")
    rescue e : IO::Error
      Log.debug(exception: e) { "rxloop: i/o error" }
      queue << RxCrashed.new(e)
    rescue e : Exception
      Log.error(exception: e) { "rxloop: uncaught exception" }
      queue << RxCrashed.new(e)
    end

    # Receive loop for an HTTP WebSocket.
    def self.rxloop(queue : ControlQueue, socket : HTTP::WebSocket, &fn : IO ->) : Nil
      queue << RxStarted.new

      socket.on_message do |string|
        fn.call(IO::Memory.new(string))
      end

      socket.on_binary do |payload|
        fn.call(IO::Memory.new(payload))
      end

      socket.on_close do |code, detail|
        queue << RxStopped.new(detail.present? ? detail : "connection closed by the other side")
      end

      socket.run
    rescue e : Exception
      Log.error(exception: e) { "rxloop: uncaught exception" }
      queue << RxCrashed.new(e)
    end

    alias RxProc = HTTP::WebSocket | Socket ->
    alias CtlProc = HTTP::WebSocket | Socket, ControlMessage ->

    def self.msgloop(
      id : EntityId,
      control : ControlQueue,
      conn : SocketConn,
      renew : Bool,
      observations : AtomicQueue,
      frx : RxProc,
      fctl : CtlProc,
    ) : Nil
      Log.trace { "#{id}: connect" }

      begin
        socket = connect(conn)
      rescue e : IO::Error
        Log.debug(exception: e) { "#{id}: unavailable" }
        observations << ClientUnavailable.new(id)
        return
      end

      observations << ClientUp.new(id)

      Log.debug { "#{id}: up" }

      rx = WaitGroup.new
      rx.spawn { frx.call(socket) }

      begin
        loop do
          message = control.shift
          Log.trace { "#{id}: #{message}" }

          fctl.call(socket, message)
        end
      rescue e : IO::Error
      ensure
        # This should close the rxloop.
        socket.close rescue nil
        # Wait for it (or not if it's already closed or if it crashed).
        rx.wait
      end

      if renew
        Log.trace { "#{id}: closed or crashed, renew=true, unavailable" }
        observations << ClientUnavailable.new(id)
      else
        Log.trace { "#{id}: closed or crashed, renew=false, down" }
        observations << ClientDn.new(id, e.try(&.message) || "connection closed")
      end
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
      true # Sockets can receive stuff any moment
    end

    def deadline? : Time::Instant?
      @state.as?(Cooldown).try(&.deadline)
    end

    def turnover(observations : AtomicQueue) : Entity
      return self unless cooldown = @state.as?(Cooldown)
      return self unless cooldown.finished?

      StreamClientMachine.spawn(observations, @spec, cooldown.attempt + 1)
    end

    def dismiss : WaitGroup
      @control << DismissMessage.new
      @dismissal
    end

    def rewrite(observation : ClientUp) : Entity?
      return self unless @id == observation.id

      @state = Up.new
      self
    end

    def rewrite(observation : ClientDn) : Entity?
      return self unless @id == observation.id

      @state = Dn.new(observation.detail)
      self
    end

    def rewrite(observation : ClientUnavailable) : Entity?
      return self unless @id == observation.id

      if connecting = @state.as?(Connecting)
        @state = Cooldown.new(connecting.attempt, @rng)
        return self
      end

      # Delete entity to restart.
      nil
    end

    def rewrite(observation : ClientReady) : Entity?
      return self unless @id == observation.id

      assert @state.is_a?(Busy)
      @state = Up.new

      self
    end

    def rewrite(observation : ClientOutboundRejected) : Entity?
      return self unless @id == observation.id

      @rejected_messages << observation.message
      self
    end

    def rewrite(observation : Observation) : Entity?
      self
    end

    def step(messages : Set(Term), outstanding_messages : Set(Term)) : Nil
      # Forget messages that the circuit got rid of.
      @rejected_messages &= messages

      # Don't execute accepted and rejected messages.
      outstanding_messages -= @rejected_messages
      return if outstanding_messages.empty?

      # TODO: Right now, we don't add or remove messages to the batch that is
      # already running. Instead, we wait until the batch finishes. Thus we only
      # need to handle added messages. This is a very naive implementation.
      return unless @state.is_a?(Up)

      @control << OutboundMessageBatch.new(outstanding_messages)
      @state = Busy.new
    end
  end

  class StreamClientMachine < ClientMachine
    Log = ::Log.for(self)

    private def self.msgloop(id : EntityId, control : ControlQueue, spec : SocketSpec, observations : AtomicQueue) : Nil
      frx = ->(socket : HTTP::WebSocket | Socket) do
        ClientMachine.rxloop(control, socket) do |io|
          term = spec.decoder.format.decode(io)
          control << RxInboundAccepted.new(term)
        rescue e : Net::Format::DecodeError
          control << RxInboundRejected.new(e)
        end
      end

      fctl = ->(socket : HTTP::WebSocket | Socket, message : ControlMessage) do
        case message
        in RxStarted
        in RxStopped, DismissMessage, RxConfirmationReceived
          raise IO::EOFError.new
        in RxCrashed
          raise message.cause
        in RxInboundAccepted
          observations << ClientInboundAccepted.new(id, message.term)
        in RxInboundRejected
          observations << ClientInboundRejected.new(id, message.cause.message || "inbound decode error")
        in OutboundMessageBatch
          message.terms.each do |term|
            case socket
            when HTTP::WebSocket
              socket.stream do |dst|
                spec.encoder.format.encode(dst, term)
              end
            else
              NetFramer.encode(socket) do |dst|
                spec.encoder.format.encode(dst, term)
              end
            end

            observations << ClientOutboundAccepted.new(id, term)
          rescue e : Net::Format::EncodeError
            observations << ClientOutboundRejected.new(id, term, e.message || "outbound encode error")
            # Re-raise as IO::Error. This will in turn close the underlying socket and
            # terminate the client. We are this harsh because we can't keep sending
            # outbound messages after the encoder has failed: we may be hanging off
            # of a partial write, so if we send more outbound messages, we'll break
            # everything completely.
            raise IO::Error.new("outbound encode error")
          end

          observations << ClientReady.new(id)
        end
      end

      ClientMachine.msgloop(id, control, spec.conn, spec.renew, observations, frx, fctl)
    end

    def self.spawn(observations : AtomicQueue(Observation), spec : SocketSpec, attempt : UInt32 = 0u32) : StreamClientMachine
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) StreamClientMachine##{id}") do
        msgloop(id, control, spec, observations)
      rescue e : Exception
        Log.error(exception: e) { "#{id}: uncaught exception" }
        observations << ClientDn.new(id, e.message || "implementation error")
      end

      new(id, control, dismissal, spec, attempt)
    end
  end

  class HandoffClientMachine < ClientMachine
    private def self.msgloop(id : EntityId, control : ControlQueue, spec : SocketSpec, observations : AtomicQueue) : Nil
      frx = ->(socket : HTTP::WebSocket | Socket) do
        ClientMachine.rxloop(control, socket) do |io|
          # `9` is the longest command -- "received" -- plus one delimiter.
          command = io.gets(delimiter: ' ', limit: 9).try(&.rstrip.downcase)

          case command
          when "data"
            # The other side sends us some data. We relay it to the control fiber.
            # The control fiber will acknowledge receipt with `received`.
            begin
              term = spec.decoder.format.decode(io)
              control << RxInboundAccepted.new(term)
            rescue e : Net::Format::DecodeError
              control << RxInboundRejected.new(e)
            end
          when "received"
            # The other side confirms receipt of a message.
            hexdigest = io.read_string(bytesize: 32)
            if hexdigest.nil?
              raise IO::Error.new("handoff: invalid hexdigest")
            end

            control << RxConfirmationReceived.new(hexdigest)
          else
            raise IO::Error.new("handoff: protocol violation")
          end
        end
      end

      pending = Set(Term).new

      fctl = ->(socket : HTTP::WebSocket | Socket, message : ControlMessage) do
        case message
        in RxStarted
        in RxStopped, DismissMessage
          raise IO::EOFError.new("connection closed")
        in RxCrashed
          raise message.cause
        in RxConfirmationReceived
          pending.each do |term|
            next unless Term.hexdigest(term) == message.hexdigest

            observations << ClientOutboundAccepted.new(id, term)
            pending.delete(term)
            break
          end

          if pending.empty?
            observations << ClientReady.new(id)
          end
        in RxInboundAccepted
          # Confirm receipt of the message.
          ClientMachine.send(socket) do |io|
            io << "received " << Term.hexdigest(message.term)
          end

          observations << ClientInboundAccepted.new(id, message.term)
        in RxInboundRejected
          observations << ClientInboundRejected.new(id, message.cause.message || "inbound decode error")
        in OutboundMessageBatch
          message.terms.each do |term|
            pending << term

            ClientMachine.send(socket) do |io|
              io << "data "
              spec.encoder.format.encode(io, term)
            end
          rescue e : Net::Format::EncodeError
            observations << ClientOutboundRejected.new(id, term, e.message || "outbound encode error")
            raise IO::Error.new("outbound encode error")
          end
        end
      end

      ClientMachine.msgloop(id, control, spec.conn, spec.renew, observations, frx, fctl)
    end

    def self.spawn(observations : AtomicQueue(Observation), spec : SocketSpec, attempt : UInt32 = 0u32) : HandoffClientMachine
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) HandoffClientMachine##{id}") do
        msgloop(id, control, spec, observations)
      rescue e : Exception
        Log.error(exception: e) { "#{id}: uncaught exception" }
        observations << ClientDn.new(id, e.message || "implementation error")
      end

      new(id, control, dismissal, spec, attempt)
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
