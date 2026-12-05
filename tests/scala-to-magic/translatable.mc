# package foo.bar
# package baz
from scala.collection import mutable
from scala.util import Try, Success as S, *
from scala.math.Ordering import witness *
from scala.math import max as mx, witness *
from scala.concurrent import *, witness *

abstract class Abs(x: Int):
    protected def f: Int
    protected[bar] def g: Int
    inline val l: Long = 123
    open val fl = (1.5: Float)

abstract case class AbsCase(x: Int)

open class Base(open val x: Int, y: String) extends Serializable:
    """ A class with a self alias.
        The docstring has two lines.
    """
    val self: Serializable
    private val outer: {self} = self
    open def f(xs: *Int): Int = g(*xs)
    open def g(xs: Seq[Int]): Int = xs.sum
    open def h(b: => Boolean, f: Int => Int): Boolean = not b and f(1) == 2 or x > 3
    open def i = (not (x == 1)) == True
    open def j = (x & 1) == 0 and (x | 2) != 3
    open def k = x `max` 3
    open def m = s"value: {x}, {x + 1} \n {{braces}}"
    open def n = outer.toString
    open def o = List((1, "a"), (2, "b"))
    open def p = (??? : Int)
    open def q = ((new Base(1, "")): Serializable)
    open def r = List(*(1 `to` 3))

    open class Inner:
        open def get = outer.x

open class SelfC:
    """ A self alias named `self`"""
    val self: SelfD
    private val _self_ : {self} = self
    open def foo = 2
    open def bar = self.foo
    open val baz = _self_.foo

open class SelfD extends SelfC

trait Ord:
    type Self

object Givens:
    """ An infix type as a parent"""
    witness object given_is_Int_Ord extends (Int `is` Ord):
        def zero = 0

case class C(a: Int, b: String):
    derive CanEqual

case class DerivesSelf(a: Int):
    """ A derives clause and a self type."""
    derive CanEqual
    val self: Serializable
    private val outer: {self} = self
    def f = outer

object NewWithSelf:
    val x =
        new Object:
            val self: Serializable
            private val outer: {self} = self
            def f = outer

object Annots:
    def f(x: Int) = g(x: @unchecked @deprecated("old"))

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
    val chars = List(c'a', c'\n', c'"', c"'", c'\\', c'\u0001', c'{{', c'}}', c'λ')

    def isA(ch: Char) =
        match ch:
        case c'a' | c'A': True
        case _: False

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
            y = x * 2
            y > 0

    def andParensBlock(b: Boolean) =
        x == 0 and:
            b or:
                y = x * 2
                y > 0

    def plusBlock =
        x + local:
            y = x * 2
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
            s = x.toString
            s.length
        .sum

    val chain3 =
        xs.foldLeft(0): (acc, x) =>
            y = acc + 1
            y
        .toString.length

    val chain4 =
        xs.collect:
            case (x: Int): x
        .map[Int](_ + 1)

    val chain5 =
        xs.collect:
            case (x: List[_]): x

    val chain6 =
        xs.collect: x =>
            match x.toString:
            case "1": 1

    val (wild1: List[?], wild2: Option[?]) = ((List(1), Some(2)): @unchecked)
    for x in xs:
        val (wild3: List[?], wild4) = (List(x), x)
        println(wild4)
    def g(x: Any, y: Any): Int = 0

    val args1 =
        g(1, local:
            y = 1
            y
        )

    val args2 =
        g(y =>
            z = y
            z
        , 2)

    val args3 =
        g(x, match x:
            case 1: "one"
            case _: "other"
        )

    val args4 =
        g(
            y =
                y = 1
                y
            , x = 1
        )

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
        open def me = _self_

    open class Traverser:
        open def traverse(x: Int) = x

    val newSel1 =
        new Traverser:
            val y = 1
        .traverse(2)

    val newSel2 =
        new Traverser:
            val y = 1
        .traverse(2).toString

    val newSel3 =
        new Traverser:
            pass
        .traverse(3)

    val newSel4 = (new Traverser).traverse(4)

    object PostfixAfterInfix:
        from scala.language import postfixOps
        val xs = (0 `to` 4 `by` 2).toList

    def implicitParams(x: Int)(using ord: Ordering[Int], s: String) = x
    open class ImplicitClassParams()(using val ord: Ordering[Int])

    object FinalVals:
        inline val f1 = 1
        inline val f2 = f1 + 1
        inline val l: Long = 123
        inline val fl: Float = 1.5
        inline val neg: Long = -7
        val sum = (1: Long) + 2
        inline val big: Long = 4294967296

        val withEffect =
            println("a")
            2

        val notConstant: List[Int] = List(1)

    def bigLong(x: Any) =
        match x:
        case 4294967296: -4294967295
        case _: (1: Long)

    open class Cyc:
        open def `🌀=`(c: Cyc): Cyc = c
        open def +(c: Cyc): Cyc = c

    def cyc(c: Cyc, d: Cyc) = c.`🌀=`(d + d)
    def charCode = c'a'.toInt + c'\n'.toInt

    def keywordVars(p: Any) =
        match p:
        case (_ as `from`, to): `from`
        case Some((_: Int) as `from`): `from`
        case `from`.X: 0
        case (_ as `from`) :: rest: `from`

    trait Adder:
        def add(x: Int): Int

    val inferredParent: Adder =
        new:
            def add(x: Int) = x + 1

    def pairs(m: scala.collection.mutable.Map[Int, Int]) =
        m += (1, 2)
        m += (3, 4)
        m.toList :+ ((5, 6))
        List(1, 2, 3).indexWhere(_ >= 2, 1)
        s = scala.collection.mutable.Set[Int]()
        s.+=(1, 2, 3)

    def blockStats =
        local:
            it = 1
            println(it)
        local:
            it = 2
            println(it)

    witness val implicitVal: Ordering[Int] = Ordering.Int
    witness def implicitDef[T](using o: Ordering[T]): Ordering[List[T]] = ???
    witness object ImplicitObject

    def multiCond(xs: List[Int]) =
        var i := 0
        while:
            i += 1
            i < 10
        : ()

        a =
            if:
                xs.exists: x =>
                    y = x + 1
                    y > 0
            : 1
            else: 2

        match:
            j = i
            j
        :
        case 0: a
        case _: 0

    def opAssign(xs: List[Int]) =
        buf = scala.collection.mutable.ListBuffer[Int]()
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
        i += local:
            if (j > 0):
                k = j + 1
                k
            else: 2
        buf ++= xs.map(_ + 1)
        buf += local:
            k = i + j
            k * 2
        buf += i
        i += xs.matchWith:
            case Nil: 0
            case x :: _: x

    def infixChains(b: Boolean, xs: List[Int]) =
        a =
            b or:
                y = 1
                y > 0
            or b

        c =
            1 - xs.matchWith:
                case Nil: 0
                case x :: _: x
            - 3

        d =
            xs.foldLeft(0): (acc, x) =>
                y = acc + x
                y
            * 2 + 1

        e =
            1 + local:
                if (b):
                    y = 2
                    y
                else: 3
            * 2

        f = xs.nonEmpty and xs.head > 0 and xs.last > 0 and xs.length > 2 and xs.contains(42) and b
        (a, c, d, e, f)

    def receivers(xs: List[List[Int]], tree: Any) =
        v =
            tree.matchWith:
                case 1: "one"
                case _: "other"
            .length

        z =
            local:
                y = 1
                y
            .toString

        q =
            local:
                (i: String) =>
                    match i:
                    case "a": 1
                    case _: 2
            .andThen(_ + 1)

        (v, z, q)

    def pfArgs(xs: List[Any], ys: List[Int]) =
        r =
            xs.collect:
                case (i: Int): i

        t =
            xs.collect:
                case (i: Int): i

        u =
            (xs ++ ys).collectFirst:
                case (k: Int) if k > 1: k

        (r, t, u)

    def forYields(xs: List[Int], ys: List[Int], ps: List[(Int, Int)]) =
        a =
            xs.traverse: x =>
                yield:
                    y = x + 1
                    y * 2

        b =
            xs.traverse: x =>
                if x > 0:
                    for y in ys:
                        val z = x + y
                        yield:
                            w = z * 2
                            w + 1

        c =
            ps.traverse:
                case (p, q):
                    yield:
                        r = p + q
                        r

        d =
            ps.traverse:
                case (p, 1):
                    yield:
                        r = p + 1
                        r
                case _: ()

        e =
            (xs ++ ys).traverse: x =>
                for y in ys:
                    yield:
                        match x:
                        case 0: y
                        case _: x

        (a, b, c, d, e)

    def curried(x: Option[Int], g: Int => Int => Int => Int) =
        a =
            List(1, 2, 3).foldLeft:
                z = 0
                z
            .apply((x, y) => x + y)

        b =
            x.fold[Int]:
                a = 1
                a
            .apply: y =>
                b = y
                b

        c =
            g:
                a = 1
                a
            .apply:
                b = 2
                b
            .apply(3)

        (a, b, c)

    def commentedBranch(x: Int) =
        a =
            # a comment before the right-hand side
            x + 1

        if (x > 0): 1
        else if (x < 0):
            # A comment before the
            # expression of a branch
            -1
        else: 0

    def longNamedArg(f: (resType: Int) => Int, g: Int => (Int, Int) => Int) =
        a =
            f(resType = g(1000000000)(
                2000000000 + 3000000000 + 4000000000 + 4000000000,
                5000000000 + 6000000000 + 7000000000 + 8000000000
            ))

        b =
            f(resType =
                y = 1
                y
            )

        (a, b)

open class Documented(x: Int):
    """ A class with
        a multi-line doc
    """
    open def f = x + 1
    """ One-line body
        with two doc lines
    """

    open def g =
        """ Multi-line body"""
        y = x
        y * 2

    def h: Int
    """ Abstract

        with a blank line
    """

open class NoBody(y: Int)
""" No body"""

object OneLine:
    val z = 1
""" One-line body object"""

trait EmptyBodies[T]:
    def f1: AnyRef
    def f2(a: T): Unit
    open def it = new AnyRef

    open val x =
        match ((new AnyRef): Any):
        case _: 1

object Schemes:
    trait A; trait B; open class C(x: Int)
    def g(x: Any) = x

    val m =
        class _anonymous_ extends A, B:
            def f = 1

        _anonymous_()

    val n =
        g:
            class _anonymous_ extends C(1), A, B:
                def h = 2

            _anonymous_()

    def r =
        class _anonymous_ extends A, B
        _anonymous_()

    def t1 =
        try: 1 / 0
        except Throwable as _ex_ :
            match _ex_ :
            case NonFatal(ex):
                println(ex)
                0
            case _: raise

    def t2(cond: Boolean) =
        try: 1 / 0
        except Throwable as _ex_ :
            match _ex_ :
            case (ex: Exception) if cond: 1
            case (ex: AssertionError): 2
            case _: raise

    def t3 =
        try: 1 / 0
        except Throwable as _ex_ :
            match _ex_ :
            case (e: RuntimeException) if False: 1
            case e: 3
        finally: println()

object RawStrings:
    val y = 1
    val digits = r"E?(\d+)".r
    val braces = r"\{{{y}}}\n"
    val quoted = r"""a "b" \s"""

    val text =
        r"""First line.
         |  second \d line
         |last""".stripMargin

object Escapes:
    val s1 = s"a b\n"
    val s2 = f"a b"

object Projections:
    trait A:
        type B
        open class C

    type T = (_: A).B
    type U = List[(_: A).C]
    def f(x: (_: A).C): (_: A).B = ???
    type W = (_: {_: A with type B = Int}).B
    type L[X] = (_: {_: AnyRef with type F[Y] = Map[X, Y]}).F

object Guards:
    def atPhase[T](p: Int)(op: => T): T = op

    def g(x: Any) =
        match x:
        case (x: String) if:
            atPhase(1):
                y = x.length
                y > 0
        :
            println(x)
            x
        case (x: Int) if:
            x > 0 and:
                y = x + 1
                y > 2
        : x
        case _: 0

object Splices:
    val previous: Any = None

    def str =
        s"{match previous:
        case None: ""
        case p: p.toString}"

    def nested(x: Any) =
        s"{match x:
        case (x: Int):
            match x:
            case 1: "one"
        case _: ""}"

    def multiLine(x: Any) =
        s"value: {match x:
        case 1: "one"
        case _: "other"} and more"

    def multiLineIf(b: Boolean) =
        s"a{if b:
            y = 1
            y
        else: 2}b"

object Tuples:
    case class Known(instruction: Int, method: String, owner: String, callee: Int, args: List[Int], height: Int)
    case class Unknown(instruction: Int, method: String, owner: String, warning: String)
    val calls = collection.mutable.ArrayBuffer[(Int, Any)]()

    def add(call: Int, callee: Either[String, Int]) =
        calls.+=(call, callee.fold(
            w => Unknown(instruction = call, method = "methodNode", owner = "definingClass", warning = w),
            c => Known(
                instruction = call,
                method = "methodNode",
                owner = "definingClass",
                callee = c,
                args = Nil,
                height = 0
            )
        ))

    val pair =
        (1, local:
            x = 2
            x * x
        )

object Comprehensions:
    def ok(x: Int) = x > 0

    def syms(xss: List[List[Int]]) =
        [x
        for xs in xss.toSet
        for x in xs.filter: x =>
            ok(x) and x != Int.MaxValue and x != Int.MinValue and x.toString.length < 10
            and x.toString.length > 2
        if ok(x)
        ]

object PartialFunctionArgs:
    open class TypeMap:
        open def apply(tp: Int): Int = tp
        open def mapOver(tp: Int) = tp

    open class TreeTypeMap(typeMap: TypeMap, treeMap: PartialFunction[String, String]):
        open def apply(t: String) = t

    def f(t: String) =
        new TreeTypeMap(
            typeMap = new TypeMap:
                override def apply(tp: Int): Int =
                    match tp:
                    case 1: 2
                    case _: mapOver(tp)
            , treeMap = local:
                case "a": "b"
                case tree: tree
        )(t)

    def g(f: PartialFunction[Int, Int], xs: *Int) = f(1)

    def h =
        g(local:
            case x: x
        , 1, 2)

object ConstructorModifiers:
    open class A #[private]# (x: Int)
    open class B[T] #[private[ConstructorModifiers]]# (open val y: T)
    case class C #[protected]# (z: Int)

object ImportsExports:
    object A:
        object B:
            val x = 1

        val y = 2

    from A.B export x
    from A export y as z
    from A export B as D
    from .A import B as E

    open class F:
        open val g = A
        from self.g import y as w
        open def h = w

object TrailingUnderscores:
    abstract class Foo__ :
        type I_
        def f_ : I_; open val v_ : Int = 1

    def g(y_ : Int) = (y_ : Int)

object QualifiedSuper:
    open class P:
        open def f = 1

    open class C extends P:
        override open def f = super.f + 1

object OpenClasses:
    open class Plain
    class Fin
    sealed class Sea
    case class Cas(x: Int)
    private class Priv
    private[OpenClasses] class PrivEnclosing
    private[somepkg] open class PrivPackage

    def local =
        class Local
        new Local

object PairWithPartialFunction:
    val byKey: Map[Int, Any => Int] =
        Map:
            (1, local:
                case (s: String): s.length
            )

    val pair = (1, 2)

object ReferenceComparisons:
    def f(x: AnyRef, y: AnyRef, b: Boolean) =
        a = x is y
        c = x is not None
        d = not (x is y) and b
        e = (x is y) == b
        g = x.toString + "a" is y
        (a, c, d, e, g)
