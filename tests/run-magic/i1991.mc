from scala.reflect import ClassTag

class A[Foo](using tag: ClassTag[Foo]):
    object ExtractFoo:
        def unapply(foo: Foo): Boolean = True

    def isFoo(x: Any) =
        match x:
        case ExtractFoo(): True
        #case foo: Foo => true
        case _: False

    def testBind(x: Any) =
        match x:
        case (foo0: Foo): (foo0: Foo)
        case (_: Foo) as foo1: (foo1: Foo)
        case ExtractFoo() as foo2: (foo2: Foo)

object Test:
    def main(args: Array[String]): Unit =
        assert((new A[String]).isFoo("foo"))  # OK
        assert(not (new A[String]).isFoo(42))  # OK in scalac, fails in Dotty
