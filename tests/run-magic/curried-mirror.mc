from scala.deriving import *

object Test extends App:
    case class Prod0(i: Int)
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[T] = Prod0}]
        v1 = v0.fromProduct(Tuple1(13))
        val v2: Prod0 = v1
        assert(v2 == Prod0(13))
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[T, U] = Prod0}]
        v1 = v0.fromProduct(Tuple1(13))
        val v2: Prod0 = v1
        assert(v2 == Prod0(13))
    case class Prod1[A](a: A)
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[T, U] = Prod1[U]}]
        v1 = v0.fromProduct(Tuple1(13))
        val v2: Prod1[?] = v1
        assert(v2 == Prod1(13))
    case class Prod2[A, B](a: A, b: B)
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[X, Y] = Prod2[X, Y]}]
        v1 = v0.fromProduct((23, "foo"))
        val v2: Prod2[?, ?] = v1
        assert(v2 == Prod2(23, "foo"))
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[B] = Prod2[Int, B]}]
        v1 = v0.fromProduct((23, "foo"))
        val v2: Prod2[Int, ?] = v1
        assert(v2 == Prod2(23, "foo"))
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType = Prod2[Int, String]}]
        v1 = v0.fromProduct((23, "foo"))
        val v2: Prod2[Int, String] = v1
        assert(v2 == Prod2(23, "foo"))
    case class ProdV1[+A](a: A)
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[T, U] = ProdV1[U]}]
        v1 = v0.fromProduct(Tuple1(13))
        val v2: ProdV1[?] = v1
        assert(v2 == ProdV1(13))
    case class ProdV2[+A, +B](a: A, b: B)
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[#[+]#X, #[+]#Y] = ProdV2[X, Y]}]
        v1 = v0.fromProduct((23, "foo"))
        val v2: ProdV2[?, ?] = v1
        assert(v2 == ProdV2(23, "foo"))
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType[B] = ProdV2[Int, B]}]
        v1 = v0.fromProduct((23, "foo"))
        val v2: ProdV2[Int, ?] = v1
        assert(v2 == ProdV2(23, "foo"))
    local:
        v0 = summon[{_: Mirror.Product with type MirroredType = ProdV2[Int, String]}]
        v1 = v0.fromProduct((23, "foo"))
        val v2: ProdV2[Int, String] = v1
        assert(v2 == ProdV2(23, "foo"))
    sealed trait Sum0

    object Sum0:
        case class Some(i: Int) extends Sum0
        case object `None` extends Sum0

    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[T] = Sum0}]
        v1 = v0.ordinal(Sum0.Some(13))
        assert(v1 == 0)
        v2 = v0.ordinal(Sum0.`None`)
        assert(v2 == 1)
    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[T, U] = Sum0}]
        v1 = v0.ordinal(Sum0.Some(13))
        assert(v1 == 0)
        v2 = v0.ordinal(Sum0.`None`)
        assert(v2 == 1)
    sealed trait Sum1[A]

    object Sum1:
        case class Some[A](a: A) extends Sum1[A]
        case class `None`[A]() extends Sum1[A]

    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[T, U] = Sum1[U]}]
        v1 = v0.ordinal(Sum1.Some(13))
        assert(v1 == 0)
        v2 = v0.ordinal(Sum1.`None`())
        assert(v2 == 1)
    sealed trait Sum2[A, B]

    object Sum2:
        case class Left[A, B](a: A) extends Sum2[A, B]
        case class Right[A, B](b: B) extends Sum2[A, B]

    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[X, Y] = Sum2[X, Y]}]
        v1 = v0.ordinal(Sum2.Left(23))
        assert(v1 == 0)
        v2 = v0.ordinal(Sum2.Right("foo"))
        assert(v2 == 1)
    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[B] = Sum2[Int, B]}]
        v1 = v0.ordinal(Sum2.Left(23))
        assert(v1 == 0)
        v2 = v0.ordinal(Sum2.Right("foo"))
        assert(v2 == 1)
    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType = Sum2[Int, String]}]
        v1 = v0.ordinal(Sum2.Left(23))
        assert(v1 == 0)
        v2 = v0.ordinal(Sum2.Right("foo"))
        assert(v2 == 1)
    sealed trait SumV1[+A]

    object SumV1:
        case class Some[A](a: A) extends SumV1[A]
        case object `None` extends SumV1[Nothing]

    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[T, U] = SumV1[U]}]
        v1 = v0.ordinal(SumV1.Some(13))
        assert(v1 == 0)
        v2 = v0.ordinal(SumV1.`None`)
        assert(v2 == 1)
    sealed trait SumV2[+A, +B]

    object SumV2:
        case class Left[A](a: A) extends SumV2[A, Nothing]
        case class Right[B](b: B) extends SumV2[Nothing, B]

    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[#[+]#X, #[+]#Y] = SumV2[X, Y]}]
        v1 = v0.ordinal(SumV2.Left(23))
        assert(v1 == 0)
        v2 = v0.ordinal(SumV2.Right("foo"))
        assert(v2 == 1)
    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType[B] = SumV2[Int, B]}]
        v1 = v0.ordinal(SumV2.Left(23))
        assert(v1 == 0)
        v2 = v0.ordinal(SumV2.Right("foo"))
        assert(v2 == 1)
    local:
        v0 = summon[{_: Mirror.Sum with type MirroredType = SumV2[Int, String]}]
        v1 = v0.ordinal(SumV2.Left(23))
        assert(v1 == 0)
        v2 = v0.ordinal(SumV2.Right("foo"))
        assert(v2 == 1)
