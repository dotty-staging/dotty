object Test:
    def main(args: Array[String]): Unit =
        u = None.asInstanceOf[Unit]
        b = None.asInstanceOf[Byte]
        c = None.asInstanceOf[Char]
        s = None.asInstanceOf[Short]
        i = None.asInstanceOf[Int]
        l = None.asInstanceOf[Long]
        f = None.asInstanceOf[Float]
        d = None.asInstanceOf[Double]
        str = None.asInstanceOf[String]
        assertIs((), u)
        assertIs(0.toByte, b)
        assertIs(0.toChar, c)
        assertIs(0.toShort, s)
        assertIs(0, i)
        assertIs((0: Long), l)
        assertIs((0.0: Float), f)
        assertIs(0.0, d)
        assertIs(None, str)

    def assertIs(expected: Any, actual: Any): Unit = assert(java.util.Objects.equals(expected, actual))
