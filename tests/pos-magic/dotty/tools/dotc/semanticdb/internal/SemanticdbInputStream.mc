# package dotty.tools.dotc.semanticdb.internal
from java.io import IOException
from java.io import InputStream
from java.util import Arrays
from java.nio.charset import StandardCharsets
from .SemanticdbInputStream import *
from scala.collection import mutable

object SemanticdbInputStream:
    def newInstance(input: InputStream): SemanticdbInputStream =
        result = new SemanticdbInputStream(new Array[Byte](BUFFER_SIZE), input)
        result.totalBytesRetired := 0
        result

    def newInstance(buf: Array[Byte]): SemanticdbInputStream = newInstance(buf, 0, buf.length)

    def newInstance(buf: Array[Byte], off: Int, len: Int): SemanticdbInputStream =
        result = new SemanticdbInputStream(buf, None)
        result.bufferPos := off
        result.bufferSize := off + len
        result.totalBytesRetired := -off
        result.pushLimit(len)
        result

    @throws[InvalidProtocolBufferException] def readRawVarint32(input: InputStream): Int =
        firstByte = input.read()
        if (firstByte == -1): raise InvalidProtocolBufferException.truncatedMessage()
        readRawVarint32(firstByte, input)

    def readRawVarint32(firstByte: Int, input: InputStream): Int =
        if ((firstByte & 0x80) == 0): return firstByte
        var result := firstByte & 0x7f
        var offset := 7
        while (offset < 32):
            b = input.read()
            if (b == -1): raise InvalidProtocolBufferException.truncatedMessage()
            result |= (b & 0x7f) << offset
            if ((b & 0x80) == 0): return result
            offset += 7
        while (offset < 64):
            b = input.read()
            if (b == -1): raise InvalidProtocolBufferException.truncatedMessage()
            if ((b & 0x80) == 0): return result
            offset += 7
        raise InvalidProtocolBufferException.malformedVarint()

    def decodeZigZag32(n: Int): Int = (n >>> 1) ^ -(n & 1)
    def decodeZigZag64(n: Long): Long = (n >>> 1) ^ -(n & 1)
    private val DEFAULT_RECURSION_LIMIT = 100
    private val DEFAULT_SIZE_LIMIT = 64 << 20
    private val BUFFER_SIZE = 4096

open class SemanticdbInputStream #[private]# (buffer: Array[Byte], input: InputStream | Null):
    private var totalBytesRetired: Int := 0
    """The total number of bytes read before the current buffer.  The total
       bytes read up to the current position can be computed as
       {@code totalBytesRetired + bufferPos}.  This value may be negative if
       reading started in the middle of the current buffer (e.g. if the
       constructor that takes a byte array and an offset was used).
    """

    # Current position in the buffer.
    private var bufferPos: Int := 0
    # How many bytes in the buffer contain actual content (bufferSize <= buffer.length)
    private var bufferSize: Int := 0
    private var currentLimit: Int := Int.MaxValue
    private var sizeLimit := SemanticdbInputStream.DEFAULT_SIZE_LIMIT
    private var bufferSizeAfterLimit := 0
    private var lastTag := 0

    private def ensureAvailable(n: Int): Unit =
        """Ensures that at least {@code n} bytes are available in the buffer, reading
           more bytes from the input if necessary to make it so.  Caller must ensure
           that the requested space is less than BUFFER_SIZE.
        """
        if (bufferSize - bufferPos < n): refillBuffer(n)

    private def refillBuffer(n: Int): Unit =
        """Reads more bytes from the input, making at least {@code n} bytes available
           in the buffer.  Caller must ensure that the requested space is not yet
           available, and that the requested space is less than BUFFER_SIZE.
        """
        if (not tryRefillBuffer(n)): raise InvalidProtocolBufferException.truncatedMessage()

    private def tryRefillBuffer(n: Int): Boolean =
        """Tries to read more bytes from the input, making at least {@code n} bytes
           available in the buffer.  Caller must ensure that the requested space is
           not yet available, and that the requested space is less than BUFFER_SIZE.

           @return { @code true} if the bytes could be made available; { @code false}
                                                                               if the end of the stream or the current limit was reached.
        """
        if (bufferPos + n <= bufferSize):
            raise:
                new IllegalStateException(s"refillBuffer() called when {n} bytes were already available in buffer")
        if totalBytesRetired + bufferPos + n <= currentLimit and input != None:
            val pos: Int = bufferPos
            if (pos > 0):
                if (bufferSize > pos): System.arraycopy(buffer, pos, buffer, 0, bufferSize - pos)
                totalBytesRetired += pos
                bufferSize -= pos
                bufferPos := 0
            val bytesRead: Int = input.read(buffer, bufferSize, buffer.length - bufferSize)
            if (bytesRead == 0 or bytesRead < -1 or bytesRead > buffer.length):
                raise:
                    new IllegalStateException("InputStream#read(byte[]) returned invalid result: " + bytesRead + "\nThe InputStream implementation is buggy.")
            if (bytesRead > 0):
                bufferSize += bytesRead
                if (totalBytesRetired + n - sizeLimit > 0): raise InvalidProtocolBufferException.sizeLimitExceeded()
                recomputeBufferSizeAfterLimit()
                return ((bufferSize >= n) or tryRefillBuffer(n))
        False

    private def recomputeBufferSizeAfterLimit(): Unit =
        bufferSize += bufferSizeAfterLimit
        val bufferEnd: Int = totalBytesRetired + bufferSize
        if (bufferEnd > currentLimit):
            bufferSizeAfterLimit := bufferEnd - currentLimit
            bufferSize -= bufferSizeAfterLimit
        else: bufferSizeAfterLimit := 0

    open def isAtEnd: Boolean =
        """Returns true if the stream has reached the end of the input.  This is the
           case if either the end of the underlying input source has been reached or
           if the stream has reached a limit created using {@link #pushLimit(int)}.
        """
        bufferPos == bufferSize and not tryRefillBuffer(1)

    open def getTotalBytesRead() = totalBytesRetired + bufferPos

    open def pushLimit(byteLimit0: Int): Int =
        """Sets {@code currentLimit} to (current position) + {@code byteLimit}.  This
           is called when descending into a length-delimited embedded message.

           <p>Note that {@code pushLimit()} does NOT affect how many bytes the
           {@code SemanticdbInputStream} reads from an underlying {@code InputStream} when
           refreshing its buffer.  If you need to prevent reading past a certain
           point in the underlying {@code InputStream} (e.g. because you expect it to
           contain more data after the end of the message which you need to handle
           differently) then you must place a wrapper around your {@code InputStream}
           which limits the amount of data that can be read from it.

           @return the old limit.
        """
        if (byteLimit0 < 0): raise InvalidProtocolBufferException.negativeSize()
        byteLimit = byteLimit0 + totalBytesRetired + bufferPos
        val oldLimit: Int = currentLimit
        if (byteLimit > oldLimit): raise InvalidProtocolBufferException.truncatedMessage()
        currentLimit := byteLimit
        recomputeBufferSizeAfterLimit()
        oldLimit

    open def popLimit(oldLimit: Int): Unit =
        """Discards the current limit, returning to the previous limit.

           @param oldLimit The old limit, as returned by { @code pushLimit}.
        """
        currentLimit := oldLimit
        recomputeBufferSizeAfterLimit()

    @throws(classOf[IOException]) open def skipField(tag: Int): Boolean =
        """Reads and discards a single field, given its tag value.

           @return { @code false} if the tag is an endgroup tag, in which case
                           nothing is skipped.  Otherwise, returns { @code true}.
        """
        match WireFormat.getTagWireType(tag):
        case WireFormat.WIRETYPE_VARINT:
            skipRawVarint()
            True
        case WireFormat.WIRETYPE_FIXED64:
            skipRawBytes(8)
            True
        case WireFormat.WIRETYPE_LENGTH_DELIMITED:
            skipRawBytes(readRawVarint32())
            True
        case WireFormat.WIRETYPE_START_GROUP:
            skipMessage()
            checkLastTagWas:
                WireFormat.makeTag(WireFormat.getTagFieldNumber(tag), WireFormat.WIRETYPE_END_GROUP)
            True
        case WireFormat.WIRETYPE_END_GROUP: False
        case WireFormat.WIRETYPE_FIXED32:
            skipRawBytes(4)
            True
        case _: raise InvalidProtocolBufferException.invalidWireType()

    open def skipMessage(): Unit =
        """Reads and discards an entire message.  This will read either until EOF
           or until an endgroup tag, whichever comes first.
        """
        while (True):
            val tag: Int = readTag()
            if (tag == 0 or not skipField(tag)): return

    open def skipRawBytes(size: Int): Unit =
        """Reads and discards {@code size} bytes."""
        if (size <= (bufferSize - bufferPos) and size >= 0): bufferPos += size
        else: skipRawBytesSlowPath(size)

    @throws[InvalidProtocolBufferException] open def readRawVarint32(): Int =
        """Read a raw Varint from the stream.  If larger than 32 bits, discard the
           upper bits.
        """
        var pos: Int := bufferPos
        if (bufferSize == pos): return readRawVarint64SlowPath().toInt
        val buffer: Array[Byte] = self.buffer
        var x: Int := 0
        if:
            local:
                local:
                    x :=
                        buffer:
                            local:
                                pos += 1
                                pos - 1
                    x
            >= 0
        :
            bufferPos := pos
            return x
        else if (bufferSize - pos < 9): return readRawVarint64SlowPath().toInt
        else if:
            local:
                local:
                    x ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    << 7
                    x
            < 0
        : x ^= ~0 << 7
        else if:
            local:
                local:
                    x ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    << 14
                    x
            >= 0
        : x ^= (~0 << 7) ^ (~0 << 14)
        else if:
            local:
                local:
                    x ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    << 21
                    x
            < 0
        : x ^= (~0 << 7) ^ (~0 << 14) ^ (~0 << 21)
        else:
            val y: Int =
                buffer:
                    local:
                        pos += 1
                        pos - 1

            x ^= y << 28
            x ^= (~0 << 7) ^ (~0 << 14) ^ (~0 << 21) ^ (~0 << 28)
            if:
                y < 0 and buffer:
                    local:
                        pos += 1
                        pos - 1
                < 0 and buffer:
                    local:
                        pos += 1
                        pos - 1
                < 0 and buffer:
                    local:
                        pos += 1
                        pos - 1
                < 0 and buffer:
                    local:
                        pos += 1
                        pos - 1
                < 0 and buffer:
                    local:
                        pos += 1
                        pos - 1
                < 0
            : return readRawVarint64SlowPath().toInt
        bufferPos := pos
        return x
    #todo: labels is not supported

    private def skipRawVarint(): Unit =
        if (bufferSize - bufferPos >= 10):
            val buffer: Array[Byte] = self.buffer
            var pos: Int := bufferPos
            var i: Int := 0
            while (i < 10):
                if:
                    buffer:
                        local:
                            pos += 1
                            pos - 1
                    >= 0
                :
                    bufferPos := pos
                    return
                local:
                    i += 1
                    i - 1
        skipRawVarintSlowPath

    @throws(classOf[IOException]) private def skipRawVarintSlowPath: Unit =
        var i: Int := 0
        while (i < 10):
            if (readRawByte() >= 0): return
            i += 1; i - 1
        raise InvalidProtocolBufferException.malformedVarint()

    private def skipRawBytesSlowPath(size: Int): Unit =
        """Exactly like skipRawBytes, but caller must have already checked the fast
           path: (size <= (bufferSize - pos) && size >= 0)
        """
        if (size < 0): raise InvalidProtocolBufferException.negativeSize()
        if (totalBytesRetired + bufferPos + size > currentLimit):
            skipRawBytes(currentLimit - totalBytesRetired - bufferPos)
            raise InvalidProtocolBufferException.truncatedMessage()
        var pos: Int := bufferSize - bufferPos
        bufferPos := bufferSize
        refillBuffer(1)
        while (size - pos > bufferSize):
            pos += bufferSize
            bufferPos := bufferSize
            refillBuffer(1)
        bufferPos := size - pos

    @throws[InvalidProtocolBufferException] open def readTag(): Int =
        """Attempt to read a field tag, returning zero if we have reached EOF.
           Protocol message parsers use this to read tags, since a protocol message
           may legally end wherever a tag occurs, and zero is not a valid tag number.
        """
        if (isAtEnd):
            lastTag := 0
            return 0
        lastTag := readRawVarint32()
        if (WireFormat.getTagFieldNumber(lastTag) == 0): raise InvalidProtocolBufferException.invalidTag()
        lastTag

    open def readString(): String =
        val size: Int = readRawVarint32()
        if (size <= (bufferSize - bufferPos) and size > 0):
            val result: String = new String(buffer, bufferPos, size, StandardCharsets.UTF_8)
            bufferPos += size
            return result
        else if (size == 0): return ""
        else: return new String(readRawBytesSlowPath(size), StandardCharsets.UTF_8)

    open def readStringRequireUtf8(): String =
        val size: Int = readRawVarint32()
        var bytes: Array[Byte] := Array()
        var pos := bufferPos
        if (size <= (bufferSize - pos) and size > 0):
            # Fast path:  We already have the bytes in a contiguous buffer, so
            #   just copy directly from it.
            bytes := buffer
            bufferPos := pos + size
        else if (size == 0): return ""
        else:
            # Slow path:  Build a byte array first then copy it.
            bytes := readRawBytesSlowPath(size)
            pos := 0
        # TODO(martinrb): We could save a pass by validating while decoding.
        # if (!Utf8.isValidUtf8(bytes, pos, pos + size)) {
        #   throw InvalidProtocolBufferException.invalidUtf8();
        # }
        return new String(bytes, pos, size, "UTF-8")

    open def checkLastTagWas(value: Int): Unit =
        if (lastTag != value): raise InvalidProtocolBufferException.invalidEndTag()

    open def getBytesUntilLimit: Int =
        if (currentLimit == Integer.MAX_VALUE): return -1
        val currentAbsolutePosition: Int = totalBytesRetired + bufferPos
        return currentLimit - currentAbsolutePosition

    open def readDouble(): Double =
        """ Read a {@code double} field value from the stream."""
        return java.lang.Double.longBitsToDouble(readRawLittleEndian64())

    open def readFloat(): Float =
        """ Read a {@code float} field value from the stream."""
        java.lang.Float.intBitsToFloat(readRawLittleEndian32())

    open def readUInt64(): Long =
        """ Read a {@code uint64} field value from the stream."""
        readRawVarint64()

    open def readInt64(): Long =
        """ Read an {@code int64} field value from the stream."""
        readRawVarint64()

    open def readInt32(): Int =
        """ Read an {@code int32} field value from the stream."""
        readRawVarint32()

    open def readFixed64(): Long =
        """ Read a {@code fixed64} field value from the stream."""
        readRawLittleEndian64()

    open def readFixed32(): Int =
        """ Read a {@code fixed32} field value from the stream."""
        readRawLittleEndian32()

    open def readUInt32(): Int =
        """ Read a {@code uint32} field value from the stream."""
        readRawVarint32()

    open def readEnum(): Int =
        """Read an enum field value from the stream.  Caller is responsible
           for converting the numeric value to an actual enum.
        """
        readRawVarint32()

    open def readSFixed32(): Int =
        """ Read an {@code sfixed32} field value from the stream."""
        readRawLittleEndian32()

    open def readSFixed64(): Long =
        """ Read an {@code sfixed64} field value from the stream."""
        readRawLittleEndian64()

    open def readSInt32(): Int =
        """ Read an {@code sint32} field value from the stream."""
        decodeZigZag32(readRawVarint32())

    open def readSInt64(): Long =
        """ Read an {@code sint64} field value from the stream."""
        decodeZigZag64(readRawVarint64())

    open def readBool(): Boolean =
        """ Read a {@code bool} field value from the stream."""
        readRawVarint64() != 0

    @throws[InvalidProtocolBufferException] open def readRawVarint64(): Long =
        """ Read a raw Varint from the stream."""
        var pos: Int := bufferPos
        if (bufferSize == pos): return readRawVarint64SlowPath()
        val buffer: Array[Byte] = self.buffer
        var x: Long := (0: Long)
        var y: Int := 0
        if:
            local:
                local:
                    y :=
                        buffer:
                            local:
                                pos += 1
                                pos - 1
                    y
            >= 0
        :
            bufferPos := pos
            return y
        else if (bufferSize - pos < 9): return readRawVarint64SlowPath()
        else if:
            local:
                local:
                    y ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    << 7
                    y
            < 0
        : x := y ^ (~0 << 7)
        else if:
            local:
                local:
                    y ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    << 14
                    y
            >= 0
        : x := y ^ ((~0 << 7) ^ (~0 << 14))
        else if:
            local:
                local:
                    y ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    << 21
                    y
            < 0
        : x := y ^ ((~0 << 7) ^ (~0 << 14) ^ (~0 << 21))
        else if:
            local:
                local:
                    x :=
                        (y.toLong) ^ local:
                            buffer:
                                local:
                                    pos += 1
                                    pos - 1
                            .toLong << 28
                    x
            >= (0: Long)
        : x ^= (~(0: Long) << 7) ^ (~(0: Long) << 14) ^ (~(0: Long) << 21) ^ (~(0: Long) << 28)
        else if:
            local:
                local:
                    x ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    .toLong << 35
                    x
            < (0: Long)
        :
            x ^= (~(0: Long) << 7) ^ (~(0: Long) << 14) ^ (~(0: Long) << 21) ^ (~(0: Long) << 28) ^ (~(0: Long) << 35)
        else if:
            local:
                local:
                    x ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    .toLong << 42
                    x
            >= (0: Long)
        :
            x ^= (~(0: Long) << 7) ^ (~(0: Long) << 14) ^ (~(0: Long) << 21) ^ (~(0: Long) << 28) ^ (~(0: Long) << 35) ^ (~(0: Long) << 42)
        else if:
            local:
                local:
                    x ^= buffer:
                        local:
                            pos += 1
                            pos - 1
                    .toLong << 49
                    x
            < (0: Long)
        :
            x ^= (~(0: Long) << 7) ^ (~(0: Long) << 14) ^ (~(0: Long) << 21) ^ (~(0: Long) << 28) ^ (~(0: Long) << 35) ^ (~(0: Long) << 42) ^ (~(0: Long) << 49)
        else:
            x ^= buffer:
                local:
                    pos += 1
                    pos - 1
            .toLong << 56
            x ^= (~(0: Long) << 7) ^ (~(0: Long) << 14) ^ (~(0: Long) << 21) ^ (~(0: Long) << 28) ^ (~(0: Long) << 35) ^ (~(0: Long) << 42) ^ (~(0: Long) << 49) ^ (~(0: Long) << 56)
            if (x < (0: Long)):
                if:
                    buffer:
                        local:
                            pos += 1
                            pos - 1
                    < (0: Long)
                : return readRawVarint64SlowPath()
        bufferPos := pos
        x

    @throws[InvalidProtocolBufferException] private[semanticdb] open def readRawVarint64SlowPath(): Long =
        """ Variant of readRawVarint64 for when uncomfortably close to the limit."""
        var result: Long := 0
        var shift: Int := 0
        while (shift < 64):
            val b: Byte = readRawByte()
            result |= (b & 0x7F).toLong << shift
            if ((b & 0x80) == 0): return result
            shift += 7
        raise InvalidProtocolBufferException.malformedVarint()

    open def readRawLittleEndian32(): Int =
        """ Read a 32-bit little-endian integer from the stream."""
        var pos: Int := bufferPos
        if (bufferSize - pos < 4):
            refillBuffer(4)
            pos := bufferPos
        val buffer: Array[Byte] = self.buffer
        bufferPos := pos + 4
        (((buffer(pos) & 0xff)) | ((buffer(pos + 1) & 0xff) << 8) | ((buffer(pos + 2) & 0xff) << 16) | ((buffer(pos + 3) & 0xff) << 24))

    open def readRawLittleEndian64(): Long =
        """ Read a 64-bit little-endian integer from the stream."""
        var pos: Int := bufferPos
        if (bufferSize - pos < 8):
            refillBuffer(8)
            pos := bufferPos
        val buffer: Array[Byte] = self.buffer
        bufferPos := pos + 8
        (((buffer(pos).toLong & (255: Long))) | ((buffer(pos + 1).toLong & (255: Long)) << 8) | ((buffer(pos + 2).toLong & (255: Long)) << 16) | ((buffer(pos + 3).toLong & (255: Long)) << 24) | ((buffer(pos + 4).toLong & (255: Long)) << 32) | ((buffer(pos + 5).toLong & (255: Long)) << 40) | ((buffer(pos + 6).toLong & (255: Long)) << 48) | ((buffer(pos + 7).toLong & (255: Long)) << 56))

    @throws[InvalidProtocolBufferException] open def readRawByte(): Byte =
        """Read one byte from the input."""
        if (bufferPos == bufferSize): refillBuffer(1)
        buffer:
            bufferPos += 1
            bufferPos - 1

    @throws[InvalidProtocolBufferException] open def readRawBytes(size: Int): Array[Byte] =
        """Read a fixed size of bytes from the input."""
        val pos: Int = bufferPos
        if (size <= (bufferSize - pos) and size > 0):
            bufferPos := pos + size
            Arrays.copyOfRange(buffer, pos, pos + size)
        else: readRawBytesSlowPath(size)

    private def readRawBytesSlowPath(size: Int): Array[Byte] =
        """Exactly like readRawBytes, but caller must have already checked the fast
           path: (size <= (bufferSize - pos) && size > 0)
        """
        if (size <= 0):
            if (size == 0): return Internal.EMPTY_BYTE_ARRAY
            else: raise InvalidProtocolBufferException.negativeSize()
        if (totalBytesRetired + bufferPos + size > currentLimit):
            skipRawBytes(currentLimit - totalBytesRetired - bufferPos)
            raise InvalidProtocolBufferException.truncatedMessage()
        if (size < BUFFER_SIZE):
            val bytes: Array[Byte] = new Array[Byte](size)
            val pos: Int = bufferSize - bufferPos
            System.arraycopy(buffer, bufferPos, bytes, 0, pos)
            bufferPos := bufferSize
            ensureAvailable(size - pos)
            System.arraycopy(buffer, 0, bytes, pos, size - pos)
            bufferPos := size - pos
            bytes
        else:
            val originalBufferPos: Int = bufferPos
            val originalBufferSize: Int = bufferSize
            totalBytesRetired += bufferSize
            bufferPos := 0
            bufferSize := 0
            var sizeLeft: Int := size - (originalBufferSize - originalBufferPos)
            val chunks: mutable.ArrayBuffer[Array[Byte]] = new mutable.ArrayBuffer[Array[Byte]]
            while (sizeLeft > 0):
                val chunk: Array[Byte] = new Array[Byte](Math.min(sizeLeft, BUFFER_SIZE))
                var pos: Int := 0
                while (pos < chunk.length):
                    val n: Int = if ((input == None)): -1 else: input.read(chunk, pos, chunk.length - pos)
                    if (n == -1): raise InvalidProtocolBufferException.truncatedMessage()
                    totalBytesRetired += n
                    pos += n
                sizeLeft -= chunk.length
                chunks += chunk
            val bytes: Array[Byte] = new Array[Byte](size)
            var pos: Int := originalBufferSize - originalBufferPos
            System.arraycopy(buffer, originalBufferPos, bytes, 0, pos)
            for chunk in chunks:
                System.arraycopy(chunk, 0, bytes, pos, chunk.length)
                pos += chunk.length
            bytes

    open def enableAliasing(aliasing: Boolean): Unit = ()

    open def setSizeLimit(limit: Int): Int =
        if (limit < 0): raise new IllegalArgumentException("Size limit cannot be negative: " + limit)
        val oldLimit: Int = sizeLimit
        sizeLimit := limit
        oldLimit

    open def resetSizeCounter(): Unit = totalBytesRetired := -bufferPos
