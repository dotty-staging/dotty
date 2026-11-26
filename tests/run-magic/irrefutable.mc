# This tests that A.f1 does not filter its inputs, whereas A.f2 does.
# see also: tests/neg/irrefutable.scala for an example that exercises the requirement to insert case.

class Lst[+T](val id: String, val underlying: List[T]):
    def map[U](f: T => U): Lst[U] = new Lst(id, underlying.map(f))
    def withFilter(f: T => Boolean): Lst.WithFilter[T] = new Lst.WithFilter(self, f)

object Lst:
    class WithFilter[+T](lst: Lst[T], filter: T => Boolean):
        def forwardingFilter[T1](filter: T1 => Boolean): T1 => Boolean =
            t =>
                println(s"filtering {t} in {lst.id}")
                filter(t)

        def map[U](f: T => U): Lst[U] =
            Lst(lst.id, lst.underlying.withFilter(forwardingFilter(filter)).map(f))

case class Foo[T](x: T)

object A:
    def f1(xs: Lst[Foo[Int]]): Lst[Int] = [x for Foo(x: Int) in xs]
    def f2(xs: Lst[Foo[Any]]): Lst[Int] = [x for case Foo(x: Int) in xs]

@main def Test =
    xs = new Lst("xs", List(Foo(1), Foo(2), Foo(3)))
    println("=== mapping xs with A.f1 ===")
    xs1 = A.f1(xs)
    assert(xs1.underlying == List(1, 2, 3))
    ys = new Lst("ys", List(Foo(1: Any), Foo(2: Any), Foo(3: Any)))
    println("=== mapping ys with A.f2 ===")
    ys1 = A.f2(ys)
    assert(ys1.underlying == List(1, 2, 3))
