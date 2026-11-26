enum Opt[+T]:
    derive Eq
    case Sm[T](t: T) extends Opt[T]
    case Nn

from scala.deriving import *
from scala.compiletime import erasedValue, summonInline

trait Eq[T]:
    def eqv(x: T, y: T): Boolean

object Eq:
    witness object given_Eq_Int extends Eq[Int]:
        def eqv(x: Int, y: Int) = x == y

    inline def summonAll[T <: Tuple]: List[Eq[?]] =
        inline match erasedValue[T]:
        case (_: EmptyTuple): Nil
        case (_: (t *: ts)): summonInline[Eq[t]] :: summonAll[ts]

    def check(elem: Eq[?])(x: Any, y: Any): Boolean = elem.asInstanceOf[Eq[Any]].eqv(x, y)
    def iterator[T](p: T) = p.asInstanceOf[Product].productIterator

    def eqSum[T](s: Mirror.SumOf[T], elems: List[Eq[?]]): Eq[T] =
        new Eq[T]:
            def eqv(x: T, y: T): Boolean =
                ordx = s.ordinal(x)
                (s.ordinal(y) == ordx) and check(elems(ordx))(x, y)

    def eqProduct[T](p: Mirror.ProductOf[T], elems: List[Eq[?]]): Eq[T] =
        new Eq[T]:
            def eqv(x: T, y: T): Boolean =
                iterator(x).zip(iterator(y)).zip(elems.iterator).forall:
                    case ((x, y), elem): check(elem)(x, y)

    inline witness def derived[T](using m: Mirror.Of[T]): Eq[T] =
        elemInstances = summonAll[m.MirroredElemTypes]
        inline match m:
        case (s: Mirror.SumOf[T]): eqSum(s, elemInstances)
        case (p: Mirror.ProductOf[T]): eqProduct(p, elemInstances)

object Test extends App:
    from .Opt import *
    val eqoi = summon[Eq[Opt[Int]]]
    assert(eqoi.eqv(Sm(23), Sm(23)))
    assert(eqoi.eqv(Nn, Nn))
