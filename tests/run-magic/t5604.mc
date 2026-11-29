# a.scala
# Fri Jan 13 11:31:47 PST 2012

object foo:
    object regular extends Duh:
        def buh(n: Long) = println("long")
        def buh(n: Double) = println("double")

    class regular:
        from .regular import *
        duh((33: Long))
        duh(3.0)
        foo.regular.duh((33: Long))
        foo.regular.duh(3.0)
        buh((66: Long))
        buh(6.0)
        foo.regular.buh((66: Long))
        foo.regular.buh(6.0)

    trait Duh:
        def duh(n: Long) = println("long")
        def duh(n: Double) = println("double")

    object bar extends Duh:
        def buh(n: Long) = println("long")
        def buh(n: Double) = println("double")

        object Main:
            def main(args: Array[String]): Unit =
                duh((33: Long))
                duh(3.0)
                foo.bar.duh((33: Long))
                foo.bar.duh(3.0)
                buh((66: Long))
                buh(6.0)
                foo.bar.buh((66: Long))
                foo.bar.buh(6.0)

object Test:
    def main(args: Array[String]): Unit = foo.bar.Main.main(None)
