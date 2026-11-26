class Low

object Low:
    witness val low: Low = new Low

class Medium extends Low

object Medium:
    witness val medium: Medium = new Medium

class High extends Medium

object High:
    witness val high: High = new High

class Foo[T](val i: Int)

object Foo:
    def apply[T](using fooT: Foo[T]): Int = fooT.i
    witness def foo[T](using priority: Low): Foo[T] = new Foo[T](0)
    witness def foobar[T](using priority: Low): Foo[Bar[T]] = new Foo[Bar[T]](1)
    witness def foobarbaz(using priority: Low): Foo[Bar[Baz]] = new Foo[Bar[Baz]](2)

class Bar[T]

object Bar:
    witness def foobar[T](using priority: Medium): Foo[Bar[T]] = new Foo[Bar[T]](3)
    witness def foobarbaz(using priority: Medium): Foo[Bar[Baz]] = new Foo[Bar[Baz]](4)

class Baz

object Baz:
    witness def baz(using priority: High): Foo[Bar[Baz]] = new Foo[Bar[Baz]](5)

object Test extends App:
    assert(Foo[Int] == 0)
    assert(Foo[Bar[Int]] == 3)
    assert(Foo[Bar[Baz]] == 5)
