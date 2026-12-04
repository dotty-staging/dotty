# package dotty.tools.dotc.semanticdb.internal
from java.nio import ByteBuffer
from java.nio.charset import StandardCharsets
from java.security import MessageDigest

object MD5:
    def compute(string: String): String = compute(string.getBytes(StandardCharsets.UTF_8))

    def compute(buffer: Array[Byte]): String =
        md = MessageDigest.getInstance("MD5")
        md.update(buffer)
        bytesToHex(md.digest())

    private val hexArray =
        Array(
            c'0',
            c'1',
            c'2',
            c'3',
            c'4',
            c'5',
            c'6',
            c'7',
            c'8',
            c'9',
            c'A',
            c'B',
            c'C',
            c'D',
            c'E',
            c'F'
        )

    private def bytesToHex(bytes: Array[Byte]): String =
        hexChars = new Array[Char](bytes.length * 2)
        var j := 0
        while (j < bytes.length):
            val v: Int = bytes(j) & 0xFF
            hexChars(j * 2) := hexArray(v >>> 4)
            hexChars(j * 2 + 1) := hexArray(v & 0x0F)
            j += 1
        new String(hexChars)
