from scala.collection import mutable
from scala.annotation import tailrec

object datatypes:
    from .typeclasses import *

    # An algebraic datatype
    enum Lst[+T]:
        derive Eq, Pickler, Show
        case Cons[T](hd: T, tl: Lst[T]) extends Lst[T]
        case Nil

    object Lst

    # A simple product type
    case class Pair[T](x: T, y: T):
        derive Eq, Pickler, Show

    # another ADT
    sealed trait Either[+L, +R] extends Product, Serializable:
        derive Eq, Pickler, Show

    case class Left[L](x: L) extends Either[L, Nothing]
    case class Right[R](x: R) extends Either[Nothing, R]

    # a case object
    case object Thing:
        derive Eq, Pickler, Show

object typeclasses:
    # A type class
    trait Eq[T]:
        def eql(x: T, y: T): Boolean

    object Eq:
        from scala.compiletime import erasedValue, summonFrom
        from .compiletime import *
        from scala.deriving import *

        inline def tryEql[TT](x: TT, y: TT): Boolean =
            summonFrom:
                case (eq: Eq[TT]): eq.eql(x, y)

        inline def eqlElems[Elems <: Tuple](n: Int)(x: Product, y: Product): Boolean =
            inline match erasedValue[Elems]:
            case (_: (elem *: elems1)):
                tryEql[elem](x.productElement(n).asInstanceOf[elem], y.productElement(n).asInstanceOf[elem])
                and eqlElems[elems1](n + 1)(x, y)
            case (_: EmptyTuple): True

        transparent inline def eqlCases[Alts](n: Int)(x: Any, y: Any, ord: Int): Boolean =
            inline match erasedValue[Alts]:
            case (_: (alt *: alts1)):
                if (ord == n):
                    summonFrom:
                        case (m: Mirror.ProductOf[`alt`]):
                            eqlElems[m.MirroredElemTypes](0)(x.asInstanceOf[Product], y.asInstanceOf[Product])
                else: eqlCases[alts1](n + 1)(x, y, ord)
            case (_: EmptyTuple): False

        transparent inline def derived[T](using ev: Mirror.Of[T]): Eq[T] =
            new Eq[T]:
                def eql(x: T, y: T): Boolean =
                    inline match ev:
                    case (m: Mirror.SumOf[T]):
                        ord = m.ordinal(x)
                        ord == m.ordinal(y) and eqlCases[m.MirroredElemTypes](0)(x, y, ord)
                    case (m: Mirror.ProductOf[T]):
                        eqlElems[m.MirroredElemTypes](0)(x.asInstanceOf[Product], y.asInstanceOf[Product])

        witness object IntEq extends Eq[Int]:
            def eql(x: Int, y: Int) = x == y

    # Another type class
    trait Pickler[T]:
        def pickle(buf: mutable.ListBuffer[Int], x: T): Unit
        def unpickle(buf: mutable.ListBuffer[Int]): T

    object Pickler:
        from scala.compiletime import erasedValue, constValue, summonFrom
        from .compiletime import *
        from .deriving import *

        def nextInt(buf: mutable.ListBuffer[Int]): Int =
            try: buf.head
            finally: buf.trimStart(1)

        inline def tryPickle[T](buf: mutable.ListBuffer[Int], x: T): Unit =
            summonFrom:
                case (pkl: Pickler[T]): pkl.pickle(buf, x)

        inline def pickleElems[Elems <: Tuple](n: Int)(buf: mutable.ListBuffer[Int], x: Product): Unit =
            inline match erasedValue[Elems]:
            case (_: (elem *: elems1)):
                tryPickle[elem](buf, x.productElement(n).asInstanceOf[elem])
                pickleElems[elems1](n + 1)(buf, x)
            case (_: EmptyTuple): ()

        transparent inline def pickleCases[Alts <: Tuple](n: Int)(buf: mutable.ListBuffer[Int], x: Any, ord: Int): Unit =
            inline match erasedValue[Alts]:
            case (_: (alt *: alts1)):
                if (ord == n):
                    summonFrom:
                        case (m: Mirror.ProductOf[`alt`]): pickleElems[m.MirroredElemTypes](0)(buf, x.asInstanceOf[Product])
                else: pickleCases[alts1](n + 1)(buf, x, ord)
            case (_: EmptyTuple): ()

        inline def tryUnpickle[T](buf: mutable.ListBuffer[Int]): T =
            summonFrom:
                case (pkl: Pickler[T]): pkl.unpickle(buf)

        inline def unpickleElems[Elems <: Tuple](n: Int)(buf: mutable.ListBuffer[Int], elems: Array[Any]): Unit =
            inline match erasedValue[Elems]:
            case (_: (elem *: elems1)):
                elems(n) := tryUnpickle[elem](buf)
                unpickleElems[elems1](n + 1)(buf, elems)
            case (_: EmptyTuple): ()

        transparent inline def unpickleCase[T, Elems <: Tuple](buf: mutable.ListBuffer[Int], m: Mirror.ProductOf[T]): T =
            inline val size = constValue[Tuple.Size[Elems]]
            inline if (size == 0): m.fromProduct(EmptyTuple)
            else:
                elems = new Array[Any](size)
                unpickleElems[Elems](0)(buf, elems)
                m.fromProduct:
                    new Product:
                        def canEqual(that: Any): Boolean = True
                        def productArity: Int = size
                        def productElement(idx: Int): Any = elems(idx)

        transparent inline def unpickleCases[T, Alts <: Tuple](n: Int)(buf: mutable.ListBuffer[Int], ord: Int): T =
            inline match erasedValue[Alts]:
            case (_: (alt *: alts1)):
                if (ord == n):
                    summonFrom:
                        case (m: Mirror.ProductOf[`alt` & T]): unpickleCase[`alt` & T, m.MirroredElemTypes](buf, m)
                else: unpickleCases[T, alts1](n + 1)(buf, ord)
            case (_: EmptyTuple): raise new IndexOutOfBoundsException(s"unexpected ordinal number: {ord}")

        transparent inline def derived[T](using ev: Mirror.Of[T]): Pickler[T] =
            new:
                def pickle(buf: mutable.ListBuffer[Int], x: T): Unit =
                    inline match ev:
                    case (m: Mirror.SumOf[T]):
                        ord = m.ordinal(x)
                        buf += ord
                        pickleCases[m.MirroredElemTypes](0)(buf, x, ord)
                    case (m: Mirror.ProductOf[T]): pickleElems[m.MirroredElemTypes](0)(buf, x.asInstanceOf[Product])

                def unpickle(buf: mutable.ListBuffer[Int]): T =
                    inline match ev:
                    case (m: Mirror.SumOf[T]):
                        ord = nextInt(buf)
                        unpickleCases[T, m.MirroredElemTypes](0)(buf, ord)
                    case (m: Mirror.ProductOf[T]): unpickleCase[T, m.MirroredElemTypes](buf, m)

        witness object IntPickler extends Pickler[Int]:
            def pickle(buf: mutable.ListBuffer[Int], x: Int): Unit = buf += x
            def unpickle(buf: mutable.ListBuffer[Int]): Int = nextInt(buf)

    # A third type class, making use of labels
    trait Show[T]:
        def show(x: T): String

    object Show:
        from scala.compiletime import erasedValue, summonInline
        from .compiletime import *
        from .deriving import *
        inline def tryShow[T](x: T): String = summonInline[Show[T]].show(x)

        inline def showElems[Elems <: Tuple, Labels <: Tuple](n: Int)(x: Product): List[String] =
            inline match erasedValue[Elems]:
            case (_: (elem *: elems1)):
                inline match erasedValue[Labels]:
                case (_: (label *: labels1)):
                    formal = constValue[label]
                    actual = tryShow(x.productElement(n).asInstanceOf[elem])
                    s"{formal} = {actual}" :: showElems[elems1, labels1](n + 1)(x)
            case (_: EmptyTuple): Nil

        transparent inline def showCase[T](x: Any, m: Mirror.ProductOf[T]): String =
            label = constValue[m.MirroredLabel]
            inline match m:
            case (m: Mirror.Singleton): label
            case _:
                showElems[m.MirroredElemTypes, m.MirroredElemLabels](0)(x.asInstanceOf[Product]).mkString(
                    s"{label}(",
                    ", ",
                    ")"
                )

        transparent inline def showCases[Alts <: Tuple](n: Int)(x: Any, ord: Int): String =
            inline match erasedValue[Alts]:
            case (_: (alt *: alts1)):
                if (ord == n): showCase(x, summonInline[Mirror.ProductOf[`alt`]])
                else: showCases[alts1](n + 1)(x, ord)
            case (_: EmptyTuple): raise new MatchError(x)

        transparent inline def derived[T](using ev: Mirror.Of[T]): Show[T] =
            new:
                def show(x: T): String =
                    inline match ev:
                    case (m: Mirror.SumOf[T]):
                        ord = m.ordinal(x)
                        showCases[m.MirroredElemTypes](0)(x, ord)
                    case (m: Mirror.ProductOf[T]): showCase(x, m)

        witness object IntShow extends Show[Int]:
            def show(x: Int): String = x.toString

from .datatypes import *
from .typeclasses import *

# Tests
object Test extends App:
    val eq = implicitly[Eq[Lst[Int]]]
    val xs = Lst.Cons(11, Lst.Cons(22, Lst.Cons(33, Lst.Nil)))
    val ys = Lst.Cons(11, Lst.Cons(22, Lst.Nil))
    assert(eq.eql(xs, xs))
    assert(not eq.eql(xs, ys))
    assert(not eq.eql(ys, xs))
    assert(eq.eql(ys, ys))
    val eq2 = implicitly[Eq[Lst[Lst[Int]]]]
    val xss = Lst.Cons(xs, Lst.Cons(ys, Lst.Nil))
    val yss = Lst.Cons(xs, Lst.Nil)
    assert(eq2.eql(xss, xss))
    assert(not eq2.eql(xss, yss))
    assert(not eq2.eql(yss, xss))
    assert(eq2.eql(yss, yss))
    val buf = new mutable.ListBuffer[Int]
    val pkl = implicitly[Pickler[Lst[Int]]]
    pkl.pickle(buf, xs)
    println(buf)
    val xs1 = pkl.unpickle(buf)
    println(xs1)
    assert(xs1 == xs)
    assert(eq.eql(xs1, xs))
    val pkl2 = implicitly[Pickler[Lst[Lst[Int]]]]
    pkl2.pickle(buf, xss)
    println(buf)
    val xss1 = pkl2.unpickle(buf)
    println(xss1)
    assert(xss == xss1)
    assert(eq2.eql(xss, xss1))
    val p1 = Pair(1, 2)
    val p2 = Pair(1, 2)
    val p3 = Pair(2, 1)
    val eqp = implicitly[Eq[Pair[Int]]]
    assert(eqp.eql(p1, p2))
    assert(not eqp.eql(p2, p3))
    val pklp = implicitly[Pickler[Pair[Int]]]
    pklp.pickle(buf, p1)
    println(buf)
    val p1a = pklp.unpickle(buf)
    println(p1a)
    assert(p1 == p1a)
    assert(eqp.eql(p1, p1a))
    def showPrintln[T: Show](x: T): Unit = println(implicitly[Show[T]].show(x))
    showPrintln(xs)
    showPrintln(xss)
    val zs = Lst.Cons(Left(1), Lst.Cons(Right(Pair(2, 3)), Lst.Nil))
    showPrintln(zs)

    def pickle[T: Pickler](buf: mutable.ListBuffer[Int], x: T): Unit =
        implicitly[Pickler[T]].pickle(buf, x)

    def unpickle[T: Pickler](buf: mutable.ListBuffer[Int]): T = implicitly[Pickler[T]].unpickle(buf)

    def copy[T: Pickler](x: T): T =
        buf = new mutable.ListBuffer[Int]
        pickle(buf, x)
        unpickle[T](buf)

    def eql[T: Eq](x: T, y: T) = implicitly[Eq[T]].eql(x, y)
    val zs1 = copy(zs)
    showPrintln(zs1)
    assert(eql(zs, zs1))
    witness def listEq[T: Eq]: Eq[List[T]] = Eq.derived
    val leq = implicitly[Eq[List[Int]]]
    println(leq.eql(List(1, 2, 3), List(1, 2, 3)))
    witness def listShow[T: Show]: Show[List[T]] = Show.derived
    println(implicitly[Show[List[Int]]].show(List(1, 2, 3)))
    println(implicitly[Show[List[List[Int]]]].show(List(List(1), List(2, 3))))
    witness def listPickler[T: Pickler]: Pickler[List[T]] = Pickler.derived
    val pklList = implicitly[Pickler[List[List[Int]]]]
    val zss = List(Nil, List(1), List(2, 3))
    pklList.pickle(buf, zss)
    val zss1 = pklList.unpickle(buf)
    assert(eql(zss, zss1))
    showPrintln(zss1)
