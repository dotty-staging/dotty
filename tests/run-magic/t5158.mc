case class B(var x: Int):
    def succ(): Unit = x := x + 1

object Test:
    def main(args: Array[String]): Unit =
        b = B(0)
        match b:
        case B(x):
            #println(x)
            b.succ()
            println(x)
