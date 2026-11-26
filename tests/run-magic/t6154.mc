# scalajs: --skip

object Test:
    def foo(a: Int): Unit =
        var bar: Int := 0
        bar :=
            try: 0
            except Throwable as ex: 0
        new AnyRef:
            foo(bar)

    def main(args: Array[String]): Unit =
        try: foo(0)
        except java.lang.StackOverflowError: println("ok")
