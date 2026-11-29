# scalajs: --skip

object Test:
    def main(args: Array[String]): Unit =
        printlnStackLine(f1)
        printlnStackLine(f2)
        printlnStackLine(f3)
        printlnStackLine(f4)
        printlnStackLine(f5)
        printlnStackLine(f6)

    def f1: Unit =
        val a: Nothing = None.asInstanceOf[Nothing]  # throws here

    def f2: Unit = None.asInstanceOf[Nothing]  # throws here

    def f3: Unit =
        None.asInstanceOf[Nothing]  # throws here
        ()

    def f4: Unit =
        val n: Any = None
        n.asInstanceOf[Nothing]  # throws here
        ()

    def f5: Unit =
        val n: Any = None
        val a: Nothing = n.asInstanceOf[Nothing]  # throws here
        ()

    def f6: Unit =
        val n: Any = None

        val a: Nothing =
            local:
                println("foo")
                n  # throws here
            .asInstanceOf[Nothing]

        ()

    def printlnStackLine(t: => Any): Unit =
        try: t
        except ClassCastException as e: println(e.getStackTrace.head)
