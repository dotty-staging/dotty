trait A:
    val a = "a"

    trait Inner:
        def f = println(a)
        def h = 3

trait B extends A:
    trait Inner2 extends Inner

    def g =
        new Inner2:
            pass

object Test:
    def main(args: Array[String]): Unit =
        b =
            new B:
                pass

        b.g.f
