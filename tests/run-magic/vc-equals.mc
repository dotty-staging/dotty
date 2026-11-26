object Test extends App:
    class C(val s: Array[Int]) extends AnyVal:
        override def equals(that: Any) =
            match that:
            case (that: C): s.toList == that.s.toList
            case _: False

    def test1() =
        c = new C(Array(1, 2, 3))
        assert(c `equals` new C(Array(1, 2, 3)))
        assert(c == ((new C(Array(1, 2, 3))): Any))
        assert(c == new C(Array(1, 2, 3)))
        assert(new C(Array(1, 2, 3)) == c)
        assert(((new C(Array(1, 2, 3))): Any) == c)
        assert(new C(Array(1, 2, 3)) == c)

    trait Eql extends Any:
        def deep: Any

        override def equals(that: Any) =
            match that:
            case (that: D): deep == that.s.toList
            case _: False

    class D(val s: Array[Int]) extends AnyVal, Eql:
        def deep = s.toList

    def test2() =
        c = new D(Array(1, 2, 3))
        assert(c `equals` new D(Array(1, 2, 3)))
        assert(c == ((new D(Array(1, 2, 3))): Any))
        assert(c == new D(Array(1, 2, 3)))
        assert(new D(Array(1, 2, 3)) == c)
        assert(((new D(Array(1, 2, 3))): Any) == c)
        assert(new D(Array(1, 2, 3)) == c)

    test1()
    test2()
