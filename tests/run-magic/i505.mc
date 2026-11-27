object Test:
    def main(args: Array[String]): Unit =
        val a: Int = synchronized(1)
        val b: Long = synchronized((1: Long))
        val c: Boolean = synchronized(True)
        val d: Float = synchronized((1.0: Float))
        val e: Double = synchronized(1.0)
        val f: Byte = synchronized(1.toByte)
        val g: Char = synchronized("1")
        val h: Short = synchronized(1.toShort)
        val i: String = synchronized("Hello")
        val j: List[Int] = synchronized(List(1))
        synchronized(())
