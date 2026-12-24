require "benchmark"
require "./src/wirewright"

# - (very hard) client
#   - (easy) implement the rest of formats
#   - (med) how to prevent inbound message queue drops on reconnect?
#   - (hard) handoff link
#   - (hard) call link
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

  class StreamClientEntity
    Log = ::Log.for(self)

    alias InboundQueue = Deque(ClientInboundAccepted | ClientInboundRejected)

    alias ControlQueue = BlockingQueue(OutboundMessage | DismissMessage | RxMessage)

    defrecord OutboundMessage, term : Term

    alias RxMessage = RxStarted | RxStopped | RxCrashed | RxReceived

    defrecord RxStarted
    defrecord RxReceived, payload : Term::Blob
    defrecord RxStopped, detail : String
    defrecord RxCrashed, detail : String

    getter id : EntityId
    getter spec : SocketSpec
    getter state : State

    alias State = Connecting | Backoff | Up | Dn

    defrecord Connecting, attempt : UInt32
    defrecord Backoff, attempt : UInt32, deadline : Time::Instant
    defrecord Up
    defrecord Dn, detail : String

    MIN_RECONNECT_DELAY = 300.milliseconds
    MAX_RECONNECT_DELAY = 30.seconds

    @inbound : ClientInboundAccepted | ClientInboundRejected?
    @inbounds : InboundQueue

    # :nodoc:
    def initialize(@id, @control : ControlQueue, @dismissal : WaitGroup, @spec, attempt : UInt32, @inbounds)
      @rng = Random::PCG32.new # for backoff jitter
      now = Time.instant
      @state = Connecting.new(attempt)
    end

    private def self.rxloop(queue : ControlQueue, socket : Socket) : Nil
      queue << RxStarted.new

      while payload = NetString.decode?(socket, Term::Blob, timeout: 3.seconds)
        queue << RxReceived.new(payload)
      end

      queue << RxStopped.new("connection closed by the other side")
    rescue e : Exception
      Log.error(exception: e) { "uncaught exception" }
      queue << RxCrashed.new(e.message || "internal error")
    end

    private def self.rxloop(queue : ControlQueue, socket : HTTP::WebSocket) : Nil
      queue << RxStarted.new

      socket.on_message do |string|
        queue << RxReceived.new(Term::Blob.new(string))
      end

      socket.on_binary do |payload|
        queue << RxReceived.new(Term::Blob.new(payload))
      end

      socket.on_close do |code, detail|
        queue << RxStopped.new(detail.present? ? detail : "connection closed by the other side")
      end

      socket.run
    rescue e : Exception
      Log.error(exception: e) { "uncaught exception" }
      queue << RxCrashed.new(e.message || "internal error")
    end

    private def self.msgloop(id : EntityId, control : ControlQueue, spec : SocketSpec, observations : AtomicQueue) : Nil
      Log.trace { "#{id}: msgloop" }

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
      rx.spawn { rxloop(control, socket) }

      begin
        loop do
          msg = control.shift
          Log.debug { "#{id}: #{msg}" }

          case msg
          in RxStarted
          in RxStopped, RxCrashed, DismissMessage
            break
          in RxReceived
            begin
              term = Net::Format.decode(spec.decoder.format, msg.payload)
            rescue e : Net::Format::DecodeError
              observations << ClientInboundRejected.new(id, e)
            else
              observations << ClientInboundAccepted.new(id, term)
            end
          in OutboundMessage
            begin
              if socket.is_a?(HTTP::WebSocket)
                socket.stream do |io|
                  Net::Format.encode(io, spec.encoder.format, msg.term)
                end
              else
                Net::Format.encode(socket, spec.encoder.format, msg.term)
              end
            rescue e : Net::Format::EncodeError
              observations << ClientOutboundRejected.new(id, msg.term, e)
            else
              observations << ClientOutboundAccepted.new(id, msg.term)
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
      rescue e : Exception
        Log.error(exception: e) { "#{id}: uncaught exception" }
        observations << ClientDn.new(id, e.message || "connection closed due to an internal error")
      ensure
        # This should close the rxloop.
        socket.close rescue nil
        # Wait for it (or not if it's already closed or if it crashed).
        rx.wait
      end
    end

    def self.spawn(
      observations : AtomicQueue(Observation),
      spec : SocketSpec,
      attempt : UInt32 = 0u32,
      inbounds : InboundQueue = InboundQueue.new,
    ) : StreamClientEntity
      id = EntityId.new
      control = ControlQueue.new

      dismissal = WaitGroup.new
      dismissal.spawn(name: "(Worldboard) StreamClientEntity") do
        msgloop(id, control, spec, observations)
      end

      new(id, control, dismissal, spec, attempt, inbounds)
    end

    def pending? : Bool
      true # Sockets can receive stuff at any moment
    end

    def deadline? : Time::Instant?
      return unless backoff = @state.as?(Backoff)

      backoff.deadline
    end

    def inbound? : ClientInboundAccepted | ClientInboundRejected?
      if observation = @inbound
        return observation
      end

      return unless observation = @inbounds.shift?

      @inbound = observation
      @inbound
    end

    def turnover(observations : AtomicQueue) : Entity
      @inbound = nil

      unless backoff = @state.as?(Backoff)
        return self
      end

      now = Time.instant
      if now < backoff.deadline
        return self
      end

      StreamClientEntity.spawn(observations, @spec, backoff.attempt + 1, @inbounds)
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

      now = Time.instant

      if prev = @state.as?(Connecting)
        exp = Math.min(MIN_RECONNECT_DELAY * 2**prev.attempt, MAX_RECONNECT_DELAY)
        delay = exp * (0.5..1.0).sample(@rng) # Jitter
        @state = Backoff.new(prev.attempt + 1, now + delay)
        return self
      end

      # Delete entity. Note that this drops all unhandled inbound messages.
      nil
    end

    def rewrite(observation : ClientInboundAccepted | ClientInboundRejected) : Entity?
      unless @id == observation.id
        return self
      end

      @inbounds << observation
      self
    end

    def rewrite(observation : Observation) : Entity?
      self
    end

    def send(term : Term) : Nil
      @control << OutboundMessage.new(term)
    end
  end
end

module ::Ww::Rack::Net
  module Format
    extend self

    alias Any = Binary | Plaintext | RawJSON | TermJSON | TermML | TermPrettyML

    defrecord Binary
    defrecord Plaintext
    defrecord RawJSON
    defrecord TermJSON
    defrecord TermML
    defrecord TermPrettyML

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
        # (De)serializes terms into typed JSON. Basically, represents terms as an "AST"
        # of sorts.
        matchpi %{termjson} do
          TermJSON.new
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

    class EncodeError < Exception
    end

    def encode(io : IO, format : Binary, term : Term) : Nil
      unless payload = term.as_blob? || term.as_s?
        raise EncodeError.new("encoder: `binary` format expects a blob or string payload")
      end

      io.write(payload.to_slice) # Raw bytes or UTF-8 bytes.
    end

    def encode(io : IO, format : Plaintext, term : Term) : Nil
      unless payload = term.as_s?
        raise EncodeError.new("encoder: `plaintext` format expects a string payload")
      end

      io.write(payload.to_slice) # UTF-8 bytes.
    end

    def encode(io : IO, format : RawJSON, term : Term) : Nil
      raise "raw json"
    end

    def encode(io : IO, format : TermJSON, term : Term) : Nil
      raise "term json"
    end

    def encode(io : IO, format : TermML, term : Term) : Nil
      raise "term ml"
    end

    def encode(io : IO, format : TermPrettyML, term : Term) : Nil
      raise "term pretty ml"
    end

    class DecodeError < Exception
    end

    def decode(format : Binary, payload : Term::Blob) : Term
      Term.of(payload)
    end

    def decode(format : Plaintext, payload : Term::Blob) : Term
      unless payload.utf8?
        raise DecodeError.new("decoder: `plaintext` format expects text encoded with UTF-8")
      end

      # FIXME: Converting it to_string here seems fairly expensive. It looks like
      # an avoidable allocation.
      Term.of(payload.to_string)
    end

    def decode(format : RawJSON, payload : Term::Blob) : Term
      raise "raw json"
    end

    def decode(format : TermJSON, payload : Term::Blob) : Term
      raise "term json"
    end

    def decode(format : TermML, payload : Term::Blob) : Term
      raise "term ml"
    end

    def decode(format : TermPrettyML, payload : Term::Blob) : Term
      raise "term pretty ml"
    end

    struct Encoder
      getter src : Term
      getter format : Format::Any
      getter policy : Policy

      def initialize(@src, @format, @policy)
      end

      enum Policy
        Clog
        Discard
      end

      # Recognizes an encoder policy *term*.
      def self.policy?(term : Term) : Policy?
        # |@ rack.[network].encoder.policy
        #
        # |@summary
        # The ways in which to manifest encoding failure.
        Term.case(term) do
          # |@ rack.[network].encoder.policy
          #
          # |@pattern
          # clog
          #
          # |@block
          # Messages that were encoded successfully proceed to the remote endpoint.
          # Messages that failed to encode stay in place without further progress.
          matchpi %{clog} do
            Policy::Clog
          end

          # |@ rack.[network].encoder.policy
          #
          # |@pattern
          # discard
          #
          # |@block
          # Messages that were encoded successfully proceed to the remote endpoint.
          # Messages that were not are dropped.
          matchpi %{discard} do
            Policy::Discard
          end

          otherwise { }
        end
      end
    end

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
        # @src_
        #
        # |@block
        # Shorthand for `(@src_ text)`. E.g., instead of writing `(@x text)`, you
        # can simply write `@x`.
        matchpi %{@_} do
          format = Plaintext.new
          Encoder.new(term, format, policy: :clog)
        end

        # |@ rack.[network].encoder
        #
        # |@pattern
        # (format_ @src_ ⍊ policy_⋮ clog)
        #
        # |@key format rack.[network].format
        # The format to use. E.g., `ml`, `text`.
        #
        # |@key policy rack.[network].encoder.policy
        # How encode failure should mainifest.
        #
        # |@block
        # Constructs an *encoder* given its format and its failure mode.
        matchpi %{(formatQ_ @src_ ⍊ policy: (%optional clog policyQ_))} do
          return unless format = Format.recognize?(formatQ)
          return unless policy = Encoder.policy?(policyQ)

          Encoder.new(src, format, policy)
        end

        otherwise { }
      end
    end

    struct Decoder
      getter dst : Term
      getter format : Format::Any
      getter policy : Policy

      def initialize(@dst, @format, @policy)
      end

      enum Policy
        Discard
        Wrap
      end

      # Recognizes a decoder policy *term*.
      def self.policy?(term : Term) : Policy?
        # |@ rack.[network].decoder.policy
        #
        # |@summary
        # The ways decoding can fail.
        Term.case(term) do
          # |@ rack.[network].decoder.policy
          #
          # |@pattern
          # discard
          #
          # |@block
          # Messages that were decoded successfully are passed through. Messages
          # that were not are dropped.
          matchpi %{discard} do
            Policy::Discard
          end

          # |@ rack.[network].decoder.policy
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

          otherwise { }
        end
      end
    end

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
        # @dst_
        #
        # |@block
        # Shorthand for `(@dst_ text)`. E.g., instead of writing `(@x text)`, you
        # can simply write `@x`.
        matchpi %{@_} do
          format = Plaintext.new
          Decoder.new(term, format, policy: :discard)
        end

        # |@ rack.[network].decoder
        #
        # |@pattern
        # (format_ @dst_ ⍊ policy_⋮ discard)
        #
        # |@key format rack.[network].format
        # The format to use. E.g., `ml`, `text`.
        #
        # |@key policy rack.[network].decoder.policy
        # How decode failure should mainifest.
        #
        # |@block
        # Constructs a *decoder* given the desired format and its failure mode.
        matchpi %{(formatQ_ @dst_ ⍊ policy: (%optional discard policyQ_))} do
          return unless format = Format.recognize?(formatQ)
          return unless policy = Decoder.policy?(policyQ)

          Decoder.new(dst, format, policy)
        end

        otherwise { }
      end
    end
  end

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
      yield @encoder.src
      yield @decoder.dst

      case key = @transport.key
      in Term
      in EdgeKey then yield key.edge
      end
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
