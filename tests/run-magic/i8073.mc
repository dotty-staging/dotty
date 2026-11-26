from scala.deriving import Mirror

trait A:
    type B

object Test:
    case class CC(a: A, b: a.B)

    def test1(): Unit =
        generic = summon[Mirror.Of[CC]]

        # No language syntax for type projection of a singleton type
        # summon[generic.MirroredElemTypes =:= (A, CC#a.B)]

        val aa: {_: A with type B = Int} =
            new A:
                type B = Int

        val x: {_: CC with val a: {aa}} = CC(aa, 1).asInstanceOf[{_: CC with val a: {aa}}]  # manual `tracked`
        dependent = summon[Mirror.Of[{x}]]
        summon[dependent.MirroredElemTypes =:= (A, x.a.B)]
        assert(CC(aa, 1) == generic.fromProduct((aa, 1)))
        assert(CC(aa, 1) == dependent.fromProduct((aa, 1)))
        match x:
        case CC(a, b):
            val a1: A = a
            # Dependent pattern matching is not currently supported
            # val b1: a1.B = b
            b1 = b  # Type is CC#a.B
    end test1

    case class CCPoly[T <: A](a: T, b: a.B)

    def test2(): Unit =
        generic = summon[Mirror.Of[CCPoly[A]]]

        # No language syntax for type projection of a singleton type
        # summon[generic.MirroredElemTypes =:= (A, CCPoly[A]#a.B)]

        val aa: {_: A with type B = Int} =
            new A:
                type B = Int

        val x: CCPoly[{aa}] = CCPoly(aa, 1)
        dependent = summon[Mirror.Of[{x}]]
        summon[dependent.MirroredElemTypes =:= ({aa}, x.a.B)]
        assert(CCPoly[A](aa, 1) == generic.fromProduct((aa, 1)))
        assert(CCPoly[A](aa, 1) == dependent.fromProduct((aa, 1)))
        match x:
        case CCPoly(a, b):
            val a1: A = a
            # Dependent pattern matching is not currently supported
            # val b1: a1.B = b
            b1 = b  # Type is CC#a.B
    end test2

    enum Enum:
        case EC(a: A, b: a.B)

    def test3(): Unit =
        generic = summon[Mirror.Of[Enum.EC]]

        # No language syntax for type projection of a singleton type
        # summon[generic.MirroredElemTypes =:= (A, Enum.EC#a.B)]

        val aa: {_: A with type B = Int} =
            new A:
                type B = Int

        val x: {_: Enum.EC with val a: {aa}} = Enum.EC(aa, 1).asInstanceOf[{_: Enum.EC with val a: {aa}}]  # manual `tracked`
        dependent = summon[Mirror.Of[{x}]]
        summon[dependent.MirroredElemTypes =:= (A, x.a.B)]
        assert(Enum.EC(aa, 1) == generic.fromProduct((aa, 1)))
        assert(Enum.EC(aa, 1) == dependent.fromProduct((aa, 1)))
        match x:
        case Enum.EC(a, b):
            val a1: A = a
            # Dependent pattern matching is not currently supported
            # val b1: a1.B = b
            b1 = b  # Type is Enum.EC#a.B
    end test3

    def main(args: Array[String]): Unit =
        test1()
        test2()
        test3()
