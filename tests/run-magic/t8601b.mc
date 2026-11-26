# scalajs: --skip

object Test:
    def len(x: Array[String]): Unit = x.length
    def load(x: Array[String]): Unit = x(0)
    def newarray(i: Int): Unit = new Array[Int](i)

    def check(x: => Any) =
        try:
            x
            sys.error("failed to throw NPE!")
        except NullPointerException: ()

    def checkNegSize(x: => Any) =
        try:
            x
            sys.error("failed to throw NegativeArraySizeException!")
        except NegativeArraySizeException: ()

    def main(args: Array[String]): Unit =
        check(len(None))  # bug: did not NPE
        check(load(None))
        checkNegSize(newarray(-1))
