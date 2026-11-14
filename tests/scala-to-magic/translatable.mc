# package foo.bar
# package baz
import scala.collection.mutable
from scala.util import Try, Success as S, *
from scala.math.Ordering import *
from scala.math import max as mx, *

trait Abs(x: Int):
    #[protected]# def f: Int
    #[protected[bar]]# def g: Int
    val l = 123
    val fl = (1.5: Float)

class Base(val x: Int, y: String) extends Serializable:
    """A class with a self alias.
The docstring has two lines."""
    val self: Serializable
    private val outer: {self} = self
    def f(xs: *Int): Int = g(*xs)
    def g(xs: Seq[Int]): Int = xs.sum
    def h(b: => Boolean, f: Int => Int): Boolean = not b and f(1) == 2 or x > 3
    def i = (not (x == 1)) == True
    def j = (x & 1) == 0 and (x | 2) != 3
    def k = x `max` 3
    def m = s"value: {x}, {x + 1} \n {{braces}}"
    def n = outer.toString
    def o = List((1, "a"), (2, "b"))
    def p = (??? : Int)
    def q = ((new Base(1, "")): Serializable)
    def r = List(*(1 `to` 3))

    class Inner:
        def get = outer.x

class SelfC:
    """A self alias named `self`"""
    val self: SelfD
    private val _self_ : {self} = self
    def foo = 2
    def bar = self.foo
    val baz = _self_.foo

class SelfD extends SelfC

trait Ord:
    type Self

object Givens:
    """An infix type as a parent"""
    witness object _anonymous_ extends (Int `is` Ord):
        def zero = 0

case class C(a: Int, b: String) derives CanEqual

type Decode[S <: String] = match S:
    case {"S"}: String
    case {"B"}: Boolean

type Elem[X] <: Any = match X:
    case List[t]: t
    case _: X

def elem[X](x: X): match X:
    case List[t]: t
    case _: X
= ???

object Main:
    val chars = List("a", "\n", "\"", "'", "\\", "\u0001")
    val c: {"a"} = "a"

    def loop(xs: List[Int]): Unit =
        for x in xs:
            if x > 0:
                val y = x * 2
                for z in 1 `to` y: println(z)

    def comp(xs: List[Int]) = [x * x for x in xs if x % 2 == 0]

    def tryIt(): Int =
        try: 1 / 0
        except ArithmeticException as e: 0
        except IllegalStateException | IllegalArgumentException: 1
        finally: println("done")

    def matcher(x: Any): String =
        match x:
        case (i: Int) if i > 0: "pos"
        case List(*xs): "list"
        case ("a" | "b") as s: s
        case _: "other"

    def lambdas = List(1, 2, 3).map(_ + 1).filter(x => x > 1)

    def pf: PartialFunction[Int, Int] =
        case x if x > 0: x

    witness val ord: Ordering[String] = Ordering.String
    def tpe: {x} = x
    val x: Int = 1
    def nul = if x == 1: None else: ()
    def unitBody(): Unit = ()
    var v: Int := 0

    def assign(): Unit =
        v += 1
        v := v * 2

    def eta = lambdas.map(id)
    def id(x: Int) = x

    def orBlock(b: Boolean) =
        b or:
            val y = x * 2
            y > 0

    def andParensBlock(b: Boolean) =
        x == 0 and:
            b or:
                val y = x * 2
                y > 0

    def plusBlock =
        x + locally:
            val y = x * 2
            y

    def xs: List[Any] = Nil

    val chain1 =
        xs.collect:
            case (x: Int): x
        .toSet

    val chain2 =
        xs.filter:
            case (x: Int): True
            case _: False
        .map: x =>
            val s = x.toString
            s.length
        .sum

    val chain3 =
        xs.foldLeft(0): (acc, x) =>
            val y = acc + 1
            y
        .toString.length

    val chain4 =
        xs.collect:
            case (x: Int): x
        .map[Int](_ + 1)

    def g(x: Any, y: Any): Int = 0

    val args1 =
        g(1, locally:
            val y = 1
            y
        )

    val args2 =
        g(y =>
            val z = y
            z
        , 2)

    val args3 =
        g(x, locally:
            match x:
            case 1: "one"
            case _: "other"
        )

    val args4 =
        g(y = locally:
            val y = 1
            y
        , x = 1)

    val postfixMatch =
        xs.matchWith:
            case Nil: 0
            case _: 1

    val postfixMatchChain =
        x.matchWith:
            case 0: "zero"
            case _: "other"
        .length

    extension (_self_ : Any):
        def selfMatch =
            match _self_ :
            case (_self_ : Int): _self_ + 1
            case _: 0

    trait SelfAlias:
        private val _self_ : {self} = self
        def me = _self_

    class Traverser:
        def traverse(x: Int) = x

    val newSel1 =
        new Traverser:
            val y = 1
        .traverse(2)

    val newSel2 =
        new Traverser:
            val y = 1
        .traverse(2).toString

    val newSel3 = (new Traverser).traverse(3)

    def multiCond(xs: List[Int]) =
        var i := 0
        while:
            i += 1
            i < 10
        : ()

        val a =
            if:
                xs.exists: x =>
                    val y = x + 1
                    y > 0
            : 1
            else: 2

        match:
            val j = i
            j
        :
        case 0: a
        case _: 0

    def opAssign(xs: List[Int]) =
        val buf = scala.collection.mutable.ListBuffer[Int]()
        var i := 0
        var j := 0
        buf += 1
        buf.head += 1
        (if (i > 0): buf else: buf) += 2
        (i += 1) == ()
        i += (j += 1).hashCode
        i += (j += 1)
        (i += 1) += 2
        i += 1 += 2
        i += (if (j > 0): 1 else: 2)
        i += locally:
            if (j > 0):
                val k = j + 1
                k
            else: 2
        buf ++= xs.map(_ + 1)
        buf += locally:
            val k = i + j
            k * 2
        buf += i
        i += locally:
            match xs:
            case Nil: 0
            case x :: _: x

    def infixChains(b: Boolean, xs: List[Int]) =
        val a =
            b or:
                val y = 1
                y > 0
            or b

        val c =
            1 - locally:
                match xs:
                case Nil: 0
                case x :: _: x
            - 3

        val d =
            xs.foldLeft(0): (acc, x) =>
                val y = acc + x
                y
            * 2 + 1

        val e =
            1 + locally:
                if (b):
                    val y = 2
                    y
                else: 3
            * 2

        val f = xs.nonEmpty and xs.head > 0 and xs.last > 0 and xs.length > 2 and xs.contains(42) and b
        (a, c, d, e, f)

    def receivers(xs: List[List[Int]], tree: Any) =
        val v =
            locally:
                match tree:
                case 1: "one"
                case _: "other"
            .length

        val z =
            locally:
                val y = 1
                y
            .toString

        val q =
            locally:
                (i: String) =>
                    match i:
                    case "a": 1
                    case _: 2
            .andThen(_ + 1)

        (v, z, q)

    def pfArgs(xs: List[Any], ys: List[Int]) =
        val r =
            xs.collect:
                case (i: Int): i

        val t =
            xs.collect:
                case (i: Int): i

        val u =
            (xs ++ ys).collectFirst:
                case (k: Int) if k > 1: k

        (r, t, u)

    def forYields(xs: List[Int], ys: List[Int], ps: List[(Int, Int)]) =
        val a =
            xs.traverse: x =>
                yield:
                    val y = x + 1
                    y * 2

        val b =
            xs.traverse: x =>
                if x > 0:
                    for y in ys:
                        val z = x + y
                        yield:
                            val w = z * 2
                            w + 1

        val c =
            ps.traverse:
                case (p, q):
                    yield:
                        val r = p + q
                        r

        val d =
            ps.traverse:
                case (p, 1):
                    yield:
                        val r = p + 1
                        r
                case _: ()

        val e =
            (xs ++ ys).traverse: x =>
                for y in ys:
                    yield:
                        match x:
                        case 0: y
                        case _: x

        (a, b, c, d, e)

    def curried(x: Option[Int], g: Int => Int => Int => Int) =
        val a =
            List(1, 2, 3).foldLeft:
                val z = 0
                z
            .apply((x, y) => x + y)

        val b =
            x.fold[Int]:
                val a = 1
                a
            .apply: y =>
                val b = y
                b

        val c =
            g:
                val a = 1
                a
            .apply:
                val b = 2
                b
            .apply(3)

        (a, b, c)

    def commentedBranch(x: Int) =
        val a =
            # a comment before the right-hand side
            x + 1

        if (x > 0): 1
        elif (x < 0):
            #[ A comment before the
             * expression of a branch
            ]#
            -1
        else: 0
