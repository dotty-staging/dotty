# scalajs: --compliant-semantics

object Test:
    def f() =
        ar = Array.ofDim[Int](5)
        var x := 0
        while (x <= 5):
            println(x)
            a = ar(x)
            x += 1

    def main(args: Array[String]): Unit =
        try:
            f()
            assert(False, "should have thrown exception")
        except ArrayIndexOutOfBoundsException: ()
