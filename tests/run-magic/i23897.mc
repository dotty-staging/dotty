from scala.deriving import Mirror

trait Semigroup[A]:
    def combine(x: A, y: A): A

object Semigroup:
    witness val semigroupInt: Semigroup[Int] = _ + _
    witness val emptyTuple: Semigroup[EmptyTuple] = (x, _) => x

    witness def tupleN[H, T <: Tuple](using h: Semigroup[H], t: Semigroup[T]): Semigroup[H *: T] =
        (x, y) => h.combine(x.head, y.head) *: t.combine(x.tail, y.tail)

    def derived[A <: Product](using m: Mirror.ProductOf[A], s: Semigroup[m.MirroredElemTypes]): Semigroup[A] =
        (x, y) => m.fromTuple(s.combine(Tuple.fromProductTyped(x), Tuple.fromProductTyped(y)))

case class Foo(i: Int):
    derive Semigroup

object Foo:
    witness val overrideSemigroupInt: Semigroup[Int] = _ * _

@main def Test = assert(summon[Semigroup[Foo]].combine(Foo(2), Foo(3)) == Foo(6))
# Scala 3.3 and 3.4
#summon[Semigroup[Foo]].combine(Foo(2), Foo(3)) // => Foo(6)
# Scala 3.5+
#summon[Semigroup[Foo]].combine(Foo(2), Foo(3)) // => Foo(5)
