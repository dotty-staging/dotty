object Test:
    def main(args: Array[String]): Unit =
        ns = Array((3: Long), (3: Long), (3: Long))
        val a1: A = new A(ns(0))
        val a2: A = new A(ns(0))
        println(a1 + a2)
