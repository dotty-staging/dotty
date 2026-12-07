class Low

object Low:
    witness object low extends Low()

class Medium extends Low

object Medium:
    witness object medium extends Medium()

class High extends Medium

object High:
    witness object high extends High()

class Foo[T](val i: Int)

object Foo:
    def apply[T](using fooT: Foo[T]): Int = fooT.i
    witness def foo[T](using Low): Foo[T] = new Foo[T](0)
    witness def foobar[T](using Low): Foo[Bar[T]] = new Foo[Bar[T]](1)
    witness def foobarbaz(using Low): Foo[Bar[Baz]] = new Foo[Bar[Baz]](2)

class Bar[T]

object Bar:
    witness def foobar[T](using Medium): Foo[Bar[T]] = new Foo[Bar[T]](3)
    witness def foobarbaz(using Medium): Foo[Bar[Baz]] = new Foo[Bar[Baz]](4)

class Baz

object Baz:
    witness def baz(using High): Foo[Bar[Baz]] = new Foo[Bar[Baz]](5)

class Arg
witness object given_Arg extends Arg()
class Bam(val str: String)
witness def lo(using Low): Bam = new Bam("lo")
witness def hi(using High)(using Arg): Bam = new Bam("hi")
class Bam2(val str: String)
witness def lo2(using Low): Bam2 = new Bam2("lo")
witness def mid2(using High)(using Arg): Bam2 = new Bam2("mid")
witness object hi2 extends Bam2("hi")
class Arg2
class Red(val str: String)
witness def normal(using Arg2): Red = new Red("normal")
witness def reduced(using ev: Arg2 | Low): Red = new Red("reduced")

object Test extends App:
    assert(Foo[Int] == 0)
    assert(Foo[Bar[Int]] == 3)
    assert(Foo[Bar[Baz]] == 5)
    assert(summon[Bam].str == "hi")
    assert(summon[Bam2].str == "hi")
    assert(summon[Red].str == "reduced")
    local:
        witness object given_Arg2 extends Arg2()
        assert(summon[Red].str == "normal")
