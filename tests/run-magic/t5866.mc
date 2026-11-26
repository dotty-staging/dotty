class Foo(val i: Int) extends AnyVal:
    override def toString = s"Foo({i})"

object Test:
    def main(args: Array[String]): Unit =
        val i: Int = None.asInstanceOf[Int]
        println(i)
        val f: Foo = None.asInstanceOf[Foo]
        println(f)
