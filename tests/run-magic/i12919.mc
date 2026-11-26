case class Normal(value: String)
object Normal
case class ClassWithCaseCompanion(value: String)
case object ClassWithCaseCompanion

def instantiate[T](product: Product)(using mirror: scala.deriving.Mirror.ProductOf[T]) =
    mirror.fromProduct(product)

@main def Test: Unit =
    assert(instantiate[Normal](Tuple1("a")) == Normal("a"))  # works as expected
    assert(instantiate[{ClassWithCaseCompanion}](EmptyTuple) == ClassWithCaseCompanion)  # works as expected
    c = instantiate[ClassWithCaseCompanion](Tuple1("b"))  # throws java.lang.ClassCastException: class ClassWithCaseCompanion$ cannot be cast to class ClassWithCaseCompanion
    assert(c == ClassWithCaseCompanion("b"))  # desired behaviour
    d = instantiate[{ClassWithCaseCompanion}](EmptyTuple)
    assert(d == ClassWithCaseCompanion)
