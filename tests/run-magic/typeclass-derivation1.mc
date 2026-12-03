object Deriving:
    from scala.compiletime import *
    sealed trait Shape
    class HasSumShape[T, S <: Tuple]

    abstract class HasProductShape[T, Xs <: Tuple]:
        def toProduct(x: T): Xs
        def fromProduct(x: Xs): T

    enum Lst[+T]:
        case Cons[T](hd: T, tl: Lst[T]) extends Lst[T]
        case Nil

    object Lst:
        witness def lstShape[T]: HasSumShape[Lst[T], (Cons[T], {Nil})] = new HasSumShape

        witness def consShape[T]: HasProductShape[Lst.Cons[T], (T, Lst[T])] =
            new:
                def toProduct(xs: Lst.Cons[T]) = (xs.hd, xs.tl)
                def fromProduct(xs: (T, Lst[T])): Lst.Cons[T] = Lst.Cons(xs(0), xs(1)).asInstanceOf

        witness def nilShape[T]: HasProductShape[{Lst.Nil}, EmptyTuple] =
            new:
                def toProduct(xs: {Lst.Nil}) = Tuple()
                def fromProduct(xs: EmptyTuple) = Lst.Nil

        witness def LstEq[T: Eq]: Eq[Lst[T]] = Eq.derivedForSum
        witness def ConsEq[T: Eq]: Eq[Cons[T]] = Eq.derivedForProduct
        witness def NilEq[T]: Eq[{Nil}] = Eq.derivedForProduct

    trait Eq[T]:
        def equals(x: T, y: T): Boolean

    object Eq:
        inline def tryEq[T](x: T, y: T) = summonInline[Eq[T]].equals(x, y)

        inline def deriveForSum[Alts <: Tuple](x: Any, y: Any): Boolean =
            inline match erasedValue[Alts]:
            case (_: (alt *: alts1)):
                match x:
                case (x: `alt`):
                    match y:
                    case (y: `alt`): tryEq[alt](x, y)
                    case _: False
                case _: deriveForSum[alts1](x, y)
            case (_: EmptyTuple): False

        inline def deriveForProduct[Elems <: Tuple](xs: Elems, ys: Elems): Boolean =
            inline match erasedValue[Elems]:
            case (_: (elem *: elems1)):
                xs1 = xs.asInstanceOf[elem *: elems1]
                ys1 = ys.asInstanceOf[elem *: elems1]
                tryEq[elem](xs1.head, ys1.head) and deriveForProduct[elems1](xs1.tail, ys1.tail)
            case (_: EmptyTuple): True

        inline def derivedForSum[T, Alts <: Tuple](using ev: HasSumShape[T, Alts]): Eq[T] =
            new:
                def equals(x: T, y: T): Boolean = deriveForSum[Alts](x, y)

        inline def derivedForProduct[T, Elems <: Tuple](using ev: HasProductShape[T, Elems]): Eq[T] =
            new:
                def equals(x: T, y: T): Boolean = deriveForProduct[Elems](ev.toProduct(x), ev.toProduct(y))

        witness object eqInt extends Eq[Int]:
            def equals(x: Int, y: Int) = x == y

object Test extends App:
    from .Deriving import *
    val eq = implicitly[Eq[Lst[Int]]]
    val xs = Lst.Cons(1, Lst.Cons(2, Lst.Cons(3, Lst.Nil)))
    val ys = Lst.Cons(1, Lst.Cons(2, Lst.Nil))
    assert(eq.equals(xs, xs))
    assert(not eq.equals(xs, ys))
    assert(not eq.equals(ys, xs))
    assert(eq.equals(ys, ys))
    val eq2 = implicitly[Eq[Lst[Lst[Int]]]]
    val xss = Lst.Cons(xs, Lst.Cons(ys, Lst.Nil))
    val yss = Lst.Cons(xs, Lst.Nil)
    assert(eq2.equals(xss, xss))
    assert(not eq2.equals(xss, yss))
    assert(not eq2.equals(yss, xss))
    assert(eq2.equals(yss, yss))
