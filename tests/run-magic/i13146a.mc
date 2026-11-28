from scala.deriving import *
from scala.compiletime import erasedValue, summonInline

# File that breaks the infinite loop caused by implicit search in i13146.scala

inline def summonAll[P, T <: Tuple]: List[Eq[?]] =
    inline match erasedValue[T]:
    case (_: EmptyTuple): Nil
    case (_: (t *: ts)): loopBreaker[P, t] :: summonAll[P, ts]

inline def loopBreaker[P, T]: Eq[T] =
    """ loopBreaker stops summoning a derived typeclass instance from inside its own definition
        @note aparently it needs to be defined separately from `summonAll` to avoid an infinite loop
        in inlining.
    """
    compiletime.summonFrom:
        case (infiniteRecursion: (T =:= P)):
            compiletime.error("cannot derive Eq, it will cause an infinite loop")
        case (recursiveEvidence: (T <:< P)):
            # summonInline will work because to get here `P` must also have a Mirror instance
            Eq.derived[T](using summonInline[Mirror.Of[T]])
        case (existing: Eq[T]): existing

trait Eq[-T]:
    def eqv(x: T, y: T): Boolean

object Eq:
    witness object given_Eq_Int extends Eq[Int]:
        def eqv(x: Int, y: Int) = x == y

    def check(elem: Eq[?])(x: Any, y: Any): Boolean = elem.asInstanceOf[Eq[Any]].eqv(x, y)
    def iterator[T](p: T) = p.asInstanceOf[Product].productIterator

    def eqSum[T](s: Mirror.SumOf[T], elems: => List[Eq[?]]): Eq[T] =
        new Eq[T]:
            def eqv(x: T, y: T): Boolean =
                ordx = s.ordinal(x)
                (s.ordinal(y) == ordx) and check(elems(ordx))(x, y)

    def eqProduct[T](p: Mirror.ProductOf[T], elems: => List[Eq[?]]): Eq[T] =
        new Eq[T]:
            def eqv(x: T, y: T): Boolean =
                iterator(x).zip(iterator(y)).zip(elems.iterator).forall:
                    case ((x, y), elem): check(elem)(x, y)

    inline witness def derived[T](using m: Mirror.Of[T]): Eq[T] =
        lazy val elemInstances = summonAll[T, m.MirroredElemTypes]
        inline match m:
        case (s: Mirror.SumOf[T]): eqSum(s, elemInstances)
        case (p: Mirror.ProductOf[T]): eqProduct(p, elemInstances)
end Eq

enum Opt[+T]:
    derive Eq
    case Sm(t: T)
    case Nn

case class Rat[N](n: N, d: Opt[N]):
    derive Eq

# Loop is impossible to derive generically, uncommenting will be an error.
# case class Loop(prev: Loop) derives Eq
# object Loop:
#   val Zero = Loop(null) // just to demonstrate that this cannot be derived generically

case class Nat(prev: Opt[Nat]):
    derive Eq

enum Nat1:
    derive Eq
    case Succ(prev: Nat1)  # this recursion is ok, because the parent type will be Succ
    case Zero

@main def Test(): Unit =
    from .Opt import *
    eqoi = summon[Eq[Opt[Int]]]
    assert(eqoi.eqv(Sm(23), Sm(23)))
    assert(not eqoi.eqv(Sm(23), Sm(13)))
    assert(not eqoi.eqv(Sm(23), Nn))
    # check that Rat.derived$Eq reuses Opt.derived$Eq
    eqri = summon[Eq[Rat[Int]]]
    assert(eqri.eqv(Rat(23, Sm(23)), Rat(23, Sm(23))))
    assert(not eqri.eqv(Rat(23, Sm(23)), Rat(23, Nn)))
    assert(not eqri.eqv(Rat(23, Sm(23)), Rat(23, Sm(13))))
    # val eql = summon[Eq[Loop]]

    eqn = summon[Eq[Nat]]
    assert(eqn.eqv(Nat(Nn), Nat(Nn)))
    assert(not eqn.eqv(Nat(Nn), Nat(Sm(Nat(Nn)))))
    eqn1 = summon[Eq[Nat1]]
    assert(eqn1.eqv(Nat1.Succ(Nat1.Zero), Nat1.Succ(Nat1.Zero)))
    assert(not eqn1.eqv(Nat1.Succ(Nat1.Zero), Nat1.Succ(Nat1.Succ(Nat1.Zero))))
