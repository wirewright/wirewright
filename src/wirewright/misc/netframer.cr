# A network framing format. We use it with transports such as TCP and
# Unix sockets. The protocol is extremely straightforward:
#
# ```text
# stream
#   <alg> <chunk frame>* <inline frame>
#   <alg> <chunk frame>* <sized frame>
#
# alg
#   0x00
#     Underlying (concatenated) data is uncompressed
#   0x01
#     Underlying (concatenated) data is Gzip-compressed
#
# frame
#   <inline frame>
#   <sized frame>
#   <chunk frame>
#
# inline frame
#   <len8> <bytes(len8)>
#     len8 in 0..253
#
# sized frame
#   0xFE <len16> <bytes(len16)>
#     len16 in 0..65535 (big-endian UInt16)
#
# chunk frame
#   0xFF <bytes(16384)>
#     Fixed-size payload with no length prefix
# ```
module Ww::NetFramer
  extend self

  # :nodoc:
  #
  # Protocol frame size.
  FRAME_BYTESIZE = 16_384

  enum Opcode : UInt8
    SIZED = 254u8
    CHUNK = 255u8
  end

  enum CompressionAlgorithm : UInt8
    None = 0u8
    Gzip = 1u8
  end

  enum EncodeCompression : UInt8
    None
    GzipFast
    GzipBest
  end

  class Reader < IO
    def initialize(@src : IO)
      @buffer = uninitialized UInt8[FRAME_BYTESIZE]
      @offset = 0u32
      @size = 0u32
      @finished = false
    end

    private def more! : Nil
      return if @finished

      size = 0u32

      pass do
        next unless opv = @src.read_byte

        if opv < Opcode::SIZED.value
          size = opv.to_u32
          @finished = true
          next
        end

        # opv is a byte. So it's a byte past or equal to SIZED. So it's
        # a valid opcode.
        case Opcode.new(opv)
        in .sized?
          size = IO::ByteFormat::BigEndian.decode(UInt16, @src).to_u32
          if size > FRAME_BYTESIZE
            raise Error.new("SIZED bytesize limit exceeded")
          end
          @finished = true
        in .chunk?
          size = FRAME_BYTESIZE.to_u32
        end
      end

      @src.read_fully(@buffer.to_slice(size))
      @offset = 0u32
      @size = size
    end

    def read(slice : Bytes) : Int32
      check_open

      # Ask source for more frames.
      if @offset == @size
        more!
      end

      bytes_available = Math.min(@size - @offset, slice.size)
      (@buffer.to_unsafe + @offset).copy_to(slice.to_unsafe, bytes_available)
      @offset += bytes_available

      bytes_available.to_i
    end

    def write(slice : Bytes) : Nil
      raise Error.new("this IO is read-only")
    end
  end

  class Writer < IO
    def initialize(@sink : IO)
      @buffer = uninitialized UInt8[FRAME_BYTESIZE]
      @size = 0u32
    end

    private def submit : Bytes
      chunk = @buffer.to_unsafe.to_slice(@size)
      @size = 0u32
      chunk
    end

    # :nodoc:
    def chunk : Nil
      chunk = submit
      assert chunk.size == FRAME_BYTESIZE

      IO::ByteFormat::BigEndian.encode(Opcode::CHUNK.value, @sink)
      @sink.write(chunk)
    end

    # :nodoc:
    def fin : Nil
      assert FRAME_BYTESIZE <= UInt16::MAX

      chunk = submit

      if chunk.size < Opcode::SIZED.value
        IO::ByteFormat::BigEndian.encode(chunk.size.to_u8, @sink)
      elsif chunk.size <= UInt16::MAX
        IO::ByteFormat::BigEndian.encode(Opcode::SIZED.value, @sink)
        IO::ByteFormat::BigEndian.encode(chunk.size.to_u16, @sink)
      else
        unreachable
      end

      @sink.write(chunk)
    end

    def read(slice : Bytes) : Int32
      raise Error.new("this IO is write-only")
    end

    def write(slice : Bytes) : Nil
      check_open

      until slice.empty?
        if @size == FRAME_BYTESIZE
          chunk
        end

        spare = FRAME_BYTESIZE - @size
        if slice.size < spare
          slice.copy_to(@buffer.to_unsafe + @size, slice.size)
          @size += slice.size
          break
        end

        slice.copy_to(@buffer.to_unsafe + @size, spare)
        slice += spare
        @size += spare
      end
    end
  end

  def reader(source : IO, & : IO ->) : Nil
    reader = Reader.new(source)
    yield reader
  end

  def writer(sink : IO, & : IO ->) : Nil
    writer = Writer.new(sink)
    yield writer
    writer.fin
  end

  def encode(sink : IO, *, compression : EncodeCompression = :none, & : IO ->) : Nil
    case compression
    in .none?
      IO::ByteFormat::BigEndian.encode(CompressionAlgorithm::None.value, sink)
      writer(sink) { |io| yield io }
    in .gzip_fast?
      IO::ByteFormat::BigEndian.encode(CompressionAlgorithm::Gzip.value, sink)

      writer(sink) do |io|
        Compress::Gzip::Writer.open(io, level: Compress::Gzip::BEST_SPEED) do |gzip|
          yield gzip
        end
      end
    in .gzip_best?
      IO::ByteFormat::BigEndian.encode(CompressionAlgorithm::Gzip.value, sink)

      writer(sink) do |io|
        Compress::Gzip::Writer.open(io, level: Compress::Gzip::BEST_COMPRESSION) do |gzip|
          yield gzip
        end
      end
    end
  end

  def decode?(src : IO, *, timeout : Time::Span? = nil, & : IO ->) : Bool
    unless byte = src.read_byte
      return true # exhausted
    end

    unless algorithm = CompressionAlgorithm.from_value?(byte)
      raise IO::Error.new("got unrecognized frame compression algorithm")
    end

    # Now that we have what looks like the beginning of a new frame, enable
    # timeout on reads.
    timeout0 = src.read_timeout
    src.read_timeout = timeout

    begin
      case algorithm
      in .none?
        reader(src) { |io| yield io }
      in .gzip?
        reader(src) do |io|
          Compress::Gzip::Reader.open(io) do |gzip|
            yield gzip
          end
        end
      end

      false # not exhausted
    ensure
      # Restore old timeout.
      src.read_timeout = timeout0
    end
  end
end
