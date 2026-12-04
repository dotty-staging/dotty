# package dotty.tools.dotc
from .org.junit import Test
from .org.junit.Assert import assertEquals
from .dotty.tools.tasty.TastyHash import pjwHash64

class TastyHashTest:
    @Test def pjwHash64Tests(): Unit =
        testHash((0: Long), Array.empty)
        testHash((0: Long), Array(0))
        testHash((1: Long), Array(1))
        testHash((127: Long), Array(Byte.MaxValue))
        testHash((128: Long), Array(Byte.MinValue))
        testHash((257: Long), Array(1, 1))
        testHash((65793: Long), Array(1, 1, 1))
        testHash((16843009: Long), Array(1, 1, 1, 1))
        testHash(4311810305, Array(1, 1, 1, 1, 1))
        testHash(8623620610, Array(2, 2, 2, 2, 2))
        testHash((16843009: Long), Array.fill(1024)(1))
        testHash(48131115779314943, Array.tabulate(1024)(_.toByte))
        testHash(14729453271908912, "abcdefghijklmnopqrstuvwxyz1234567890".getBytes.nn)

    def testHash(expected: Long, arr: Array[Byte]): Unit =
        assertEquals(s"0x{expected.toHexString}L", s"0x{pjwHash64(arr).toHexString}L")
