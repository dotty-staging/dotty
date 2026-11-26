class ClassWrapper:
    sealed trait Parent
    case class Foo(x: Int, y: Int, s: String) extends Parent
    case class Bar(x: Int, y: Int) extends Parent
    case object Qux extends Parent

    def testcase(): Unit =
        mirrorParent = summon[deriving.Mirror.Of[Parent]]
        mirrorFoo = summon[deriving.Mirror.Of[Foo]]
        mirrorBar = summon[deriving.Mirror.Of[Bar]]
        mirrorQux = summon[deriving.Mirror.Of[{Qux}]]
        val fooShapedTuple: (Int, Int, String) = (23, 47, "ok")
        val barShapedTuple: (Int, Int) = (57, 71)
        val quxShapedTuple: EmptyTuple = EmptyTuple
        val foo: Foo = mirrorFoo.fromProduct(fooShapedTuple)
        val bar: Bar = mirrorBar.fromProduct(barShapedTuple)
        val qux: {Qux} = mirrorQux.fromProduct(quxShapedTuple)
        assert(foo == Foo(23, 47, "ok"))
        assert(bar == Bar(57, 71))
        assert(qux == Qux)
        fooOrd = mirrorParent.ordinal(foo)
        barOrd = mirrorParent.ordinal(bar)
        quxOrd = mirrorParent.ordinal(qux)
        assert(fooOrd == 0)
        assert(barOrd == 1)
        assert(quxOrd == 2)

@main def Test = ClassWrapper().testcase()
