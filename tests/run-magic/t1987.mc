# a.scala
# Fri Jan 13 11:31:47 PST 2012

object foo:
    object bar:
        def duh(n: Long) = println("long")
        def duh(n: Double) = println("double")
        def duh2(n: Double) = println("double")
        def duh2(n: Long) = println("long")

        object Main:
            def main(args: Array[String]): Unit =
                duh((33: Long))
                bip.bar.duh((33: Long))
                duh(33.0)
                bip.bar.duh(33.0)
                duh2((33: Long))
                bip.bar.duh2((33: Long))
                duh2(33.0)
                bip.bar.duh2(33.0)

object bip:
    trait Duh:
        def duh(n: Long) = println("long")
        def duh(n: Double) = println("double")

    trait Duh2:
        def duh2(n: Double) = println("double")
        def duh2(n: Long) = println("long")

    object bar extends Duh, Duh2:
        object Main:
            def main(args: Array[String]): Unit =
                duh((33: Long))
                bip.bar.duh((33: Long))
                duh(33.0)
                bip.bar.duh(33.0)
                duh2((33: Long))
                bip.bar.duh2((33: Long))
                duh2(33.0)
                bip.bar.duh2(33.0)

object Test:
    def main(args: Array[String]): Unit =
        foo.bar.Main.main(None)
        bip.bar.Main.main(None)
