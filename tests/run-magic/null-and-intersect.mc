object Test:
    trait Immutable
    trait Immortal
    class Bippy extends Immutable, Immortal
    class Boppy extends Immutable

    def f[T](x: Iterable[T]) =
        match x:
        case (_: Map[_, _]): 3
        case (_: Seq[_]): 2
        case (_: Iterable[_]): 1
        case _: 4

    def g(x: Bippy) =
        match x:
        case (_: (Immutable & Immortal)): 1
        case _: 2

    def h(x: Immutable) =
        match x:
        case (_: Immortal): 1
        case _: 2

    def main(args: Array[String]): Unit =
        println(f(Set(1)))
        println(f(Seq(1)))
        println(f(Map((1, 2))))
        println(f(None))
        println(g(new Bippy))
        println(g(None))
        println(h(new Bippy))
        println(h(new Boppy))
        println(h(None))
