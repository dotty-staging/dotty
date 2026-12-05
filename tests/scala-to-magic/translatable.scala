package foo.bar
package baz

import scala.collection.mutable
import scala.util.{Try, Success as S, *}
import scala.math.Ordering.given
import scala.math.{max as mx, given Ordering[?]}
import scala.concurrent.{given, *}

abstract class Abs(x: Int) {
  protected def f: Int
  protected[bar] def g: Int
  final val l = 123L
  val fl = 1.5f
}

abstract case class AbsCase(x: Int)

/** A class with a self alias.
 *  The docstring has two lines.
 */
class Base(val x: Int, y: String) extends Serializable { outer: Serializable =>
  def f(xs: Int*): Int = g(xs*)
  def g(xs: Seq[Int]): Int = xs.sum
  def h(b: => Boolean, f: Int => Int): Boolean = !b && f(1) == 2 || x > 3
  def i = !(x == 1) == true
  def j = (x & 1) == 0 && (x | 2) != 3
  def k = x max 3
  def m = s"value: $x, ${x + 1} \n {braces}"
  def n = outer.toString
  def o = List(1 -> "a", 2 -> "b")
  def p = ??? : Int
  def q = (new Base(1, ""): Serializable)
  def r = List(1 to 3*)
  class Inner { def get = outer.x }
}

/** A self alias named `self` */
class SelfC { self: SelfD =>
  def foo = 2
  def bar = this.foo
  val baz = self.foo
}

class SelfD extends SelfC

trait Ord { type Self }

/** An infix type as a parent */
object Givens {
  given Int is Ord { def zero = 0 }
}

case class C(a: Int, b: String) derives CanEqual

/** A derives clause and a self type. */
case class DerivesSelf(a: Int) derives CanEqual {
  outer: Serializable =>
  def f = outer
}

object NewWithSelf {
  val x = new Object { outer: Serializable => def f = outer }
}

object Annots {
  def f(x: Int) = g(x: @unchecked @deprecated("old"))
}

type Decode[S <: String] = S match {
  case "S" => String
  case "B" => Boolean
}
type Elem[X] <: Any = X match {
  case List[t] => t
  case _ => X
}
def elem[X](x: X): X match {
  case List[t] => t
  case _ => X
} = ???

object Main {
  val chars = List('a', '\n', '"', '\'', '\\', '\u0001', '{', '}', 'λ')
  def isA(ch: Char) = ch match { case 'a' | 'A' => true; case _ => false }
  def loop(xs: List[Int]): Unit =
    for (x <- xs; if x > 0; y = x * 2; z <- 1 to y) println(z)

  def comp(xs: List[Int]) = for x <- xs if x % 2 == 0 yield x * x

  def tryIt(): Int =
    try 1 / 0
    catch {
      case e: ArithmeticException => 0
      case _: IllegalStateException | _: IllegalArgumentException => 1
    } finally println("done")

  def matcher(x: Any): String = x match {
    case i: Int if i > 0 => "pos"
    case List(xs*) => "list"
    case s @ ("a" | "b") => s
    case _ => "other"
  }

  def lambdas = List(1, 2, 3).map(_ + 1).filter(x => x > 1)
  def pf: PartialFunction[Int, Int] = { case x if x > 0 => x }
  given ord: Ordering[String] = Ordering.String
  def tpe: x.type = x
  val x: Int = 1
  def nul = if x == 1 then null else ()
  def unitBody(): Unit = {}
  var v: Int = 0
  def assign(): Unit = { v += 1; v = v * 2 }
  def eta = lambdas.map(id _)
  def id(x: Int) = x
  def orBlock(b: Boolean) = b || {
    val y = x * 2
    y > 0
  }
  def andParensBlock(b: Boolean) = x == 0 && (b || {
    val y = x * 2
    y > 0
  })
  def plusBlock = x + {
    val y = x * 2
    y
  }
  def xs: List[Any] = Nil
  val chain1 = xs.collect { case x: Int => x }.toSet
  val chain2 = xs.filter {
    case x: Int => true
    case _ => false
  }.map { x =>
    val s = x.toString
    s.length
  }.sum
  val chain3 = xs.foldLeft(0) { (acc, x) =>
    val y = acc + 1
    y
  }.toString.length
  val chain4 = xs.collect { case x: Int => x }.map[Int](_ + 1)
  val chain5 = xs.collect { case x: List[_] => x }
  val chain6 = xs.collect(_.toString match { case "1" => 1 })
  val (wild1: List[_], wild2: Option[_]) = (List(1), Some(2)): @unchecked
  for x <- xs; (wild3: List[_], wild4) = (List(x), x) do println(wild4)
  def g(x: Any, y: Any): Int = 0
  val args1 = g(1, {
    val y = 1
    y
  })
  val args2 = g({ y =>
    val z = y
    z
  }, 2)
  val args3 = g(x, x match {
    case 1 => "one"
    case _ => "other"
  })
  val args4 = g(y = {
    val y = 1
    y
  }, x = 1)
  val postfixMatch = xs.match {
    case Nil => 0
    case _ => 1
  }
  val postfixMatchChain = x.match { case 0 => "zero" case _ => "other" }.length
  extension (self: Any) def selfMatch = self match {
    case self: Int => self + 1
    case _ => 0
  }
  trait SelfAlias { self => def me = self }
  class Traverser { def traverse(x: Int) = x }
  val newSel1 = new Traverser {
    val y = 1
  }.traverse(2)
  val newSel2 = (new Traverser {
    val y = 1
  }).traverse(2).toString
  val newSel3 = new Traverser {}.traverse(3)
  val newSel4 = new Traverser().traverse(4)
  object PostfixAfterInfix {
    import scala.language.postfixOps
    val xs = 0 to 4 by 2 toList
  }
  def implicitParams(x: Int)(implicit ord: Ordering[Int], s: String) = x
  class ImplicitClassParams(implicit val ord: Ordering[Int])
  object FinalVals {
    final val f1 = 1
    final val f2 = f1 + 1
    final val l = 123L
    final val fl = 1.5f
    final val neg = -7L
    final val sum = 1L + 2
    final val big = 4294967296L
    final val withEffect = { println("a"); 2 }
    final val notConstant: List[Int] = List(1)
  }
  def bigLong(x: Any) = x match {
    case 4294967296L => 0xFFFFFFFF00000001L
    case _ => 1L
  }
  class Cyc { def 🌀=(c: Cyc): Cyc = c; def +(c: Cyc): Cyc = c }
  def cyc(c: Cyc, d: Cyc) = c 🌀= d + d
  def charCode = 'a'.toInt + '\n'.toInt
  def keywordVars(p: Any) = p match {
    case (from, to) => from
    case Some(from: Int) => from
    case from.X => 0
    case from :: rest => from
  }
  trait Adder { def add(x: Int): Int }
  val inferredParent: Adder = new { def add(x: Int) = x + 1 }
  def pairs(m: scala.collection.mutable.Map[Int, Int]) = {
    m += 1 -> 2
    m += ((3, 4))
    m.toList :+ (5 -> 6)
    List(1, 2, 3) indexWhere (_ >= 2, 1)
    val s = scala.collection.mutable.Set[Int]()
    s += (1, 2, 3)
  }
  def blockStats = {
    { val it = 1; println(it) }
    {
      val it = 2
      println(it)
    }
  }
  implicit val implicitVal: Ordering[Int] = Ordering.Int
  implicit def implicitDef[T](implicit o: Ordering[T]): Ordering[List[T]] = ???
  implicit object ImplicitObject
  def multiCond(xs: List[Int]) = {
    var i = 0
    while ({ i += 1; i < 10 }) ()
    val a = if (xs.exists { x =>
      val y = x + 1
      y > 0
    }) 1 else 2
    { val j = i; j } match {
      case 0 => a
      case _ => 0
    }
  }
  def opAssign(xs: List[Int]) = {
    val buf = scala.collection.mutable.ListBuffer[Int]()
    var i = 0
    var j = 0
    buf += 1
    buf.head += 1
    (if (i > 0) buf else buf) += 2
    (i += 1) == ()
    i += (j += 1).hashCode
    i += (j += 1)
    (i += 1) += 2
    i += 1 += 2
    i += (if (j > 0) 1 else 2)
    i += (if (j > 0) {
      val k = j + 1
      k
    } else 2)
    buf ++= xs.map(_ + 1)
    buf += {
      val k = i + j
      k * 2
    }
    buf += { i }
    i += (xs match {
      case Nil => 0
      case x :: _ => x
    })
  }
  def infixChains(b: Boolean, xs: List[Int]) = {
    val a = b || {
      val y = 1
      y > 0
    } || b
    val c = 1 - (xs match {
      case Nil => 0
      case x :: _ => x
    }) - 3
    val d = xs.foldLeft(0) { (acc, x) =>
      val y = acc + x
      y
    } * 2 + 1
    val e = 1 + (if (b) {
      val y = 2
      y
    } else 3) * 2
    val f = xs.nonEmpty && xs.head > 0 && xs.last > 0 && xs.length > 2 && xs.contains(42) && b
    (a, c, d, e, f)
  }
  def receivers(xs: List[List[Int]], tree: Any) = {
    val v = (tree match {
      case 1 => "one"
      case _ => "other"
    }).length
    val z = { val y = 1; y }.toString
    val q = ((i: String) => i match {
      case "a" => 1
      case _ => 2
    }).andThen(_ + 1)
    (v, z, q)
  }
  def pfArgs(xs: List[Any], ys: List[Int]) = {
    val r = xs collect ({ case i: Int => i })
    val t = xs collect { case i: Int => i }
    val u = xs ++ ys collectFirst { case k: Int if k > 1 => k }
    (r, t, u)
  }
  def forYields(xs: List[Int], ys: List[Int], ps: List[(Int, Int)]) = {
    val a = for (x <- xs) yield {
      val y = x + 1
      y * 2
    }
    val b = for {
      x <- xs
      if x > 0
      y <- ys
      z = x + y
    } yield {
      val w = z * 2
      w + 1
    }
    val c = for ((p, q) <- ps) yield {
      val r = p + q
      r
    }
    val d = for (case (p, 1) <- ps) yield {
      val r = p + 1
      r
    }
    val e = for (x <- xs ++ ys; y <- ys) yield x match {
      case 0 => y
      case _ => x
    }
    (a, b, c, d, e)
  }
  def curried(x: Option[Int], g: Int => Int => Int => Int) = {
    val a = List(1, 2, 3).foldLeft {
      val z = 0
      z
    } { (x, y) =>
      x + y
    }
    val b = x.fold[Int] {
      val a = 1
      a
    } { y =>
      val b = y
      b
    }
    val c = g {
      val a = 1
      a
    } {
      val b = 2
      b
    }(3)
    (a, b, c)
  }
  def commentedBranch(x: Int) = {
    val a =
      // a comment before the right-hand side
      x + 1
    if (x > 0) {
      1
    } else if (x < 0) {
      /* A comment before the
       * expression of a branch
       */
      -1
    } else 0
  }
  def longNamedArg(f: (resType: Int) => Int, g: Int => (Int, Int) => Int) = {
    val a = f(resType = g(1000000000)(2000000000 + 3000000000 + 4000000000 + 4000000000, 5000000000 + 6000000000 + 7000000000 + 8000000000))
    val b = f(resType = {
      val y = 1
      y
    })
    (a, b)
  }
}

/** A class with
 *  a multi-line doc
 */
class Documented(x: Int) {
  /** One-line body
   *  with two doc lines
   */
  def f = x + 1

  /** Multi-line body */
  def g = {
    val y = x
    y * 2
  }

  /** Abstract
   *
   *  with a blank line
   */
  def h: Int
}

/** No body */
class NoBody(y: Int)

/** One-line body object */
object OneLine { val z = 1 }

trait EmptyBodies[T] {
  def f1: {}
  def f2(a: T): Unit { }
  def it = new {}
  val x = (new {}: Any) match { case _ => 1 }
}

object Schemes {
  trait A; trait B; class C(x: Int)
  def g(x: Any) = x
  val m = new A with B {
    def f = 1
  }
  val n = g(new C(1) with A with B {
    def h = 2
  })
  def r = new A with B
  def t1 = try 1 / 0 catch { case NonFatal(ex) => println(ex); 0 }
  def t2(cond: Boolean) = try 1 / 0 catch {
    case ex: Exception if cond => 1
    case ex: AssertionError => 2
  }
  def t3 = try 1 / 0 catch {
    case e: RuntimeException if false => 1
    case e => 3
  } finally println()
}

object RawStrings {
  val y = 1
  val digits = raw"E?(\d+)".r
  val braces = raw"\{$y}\n"
  val quoted = raw"""a "b" \s"""
  val text =
    raw"""First line.
         |  second \d line
         |last""".stripMargin
}

object Escapes {
  val s1 = s"a\sb\n"
  val s2 = f"a\sb"
}

object Projections {
  trait A { type B; class C }
  type T = A#B
  type U = List[A#C]
  def f(x: A#C): A#B = ???
  type W = (A { type B = Int })#B
  type L[X] = ({ type F[Y] = Map[X, Y] })#F
}

object Guards {
  def atPhase[T](p: Int)(op: => T): T = op
  def g(x: Any) = x match {
    case x: String if atPhase(1) {
      val y = x.length
      y > 0
    } =>
      println(x)
      x
    case x: Int if x > 0 && {
      val y = x + 1
      y > 2
    } => x
    case _ => 0
  }
}

object Splices {
  val previous: Any = null
  def str = s"${previous match { case null => ""; case p => p.toString }}"
  def nested(x: Any) = s"${x match { case x: Int => x match { case 1 => "one" }; case _ => "" }}"
  def multiLine(x: Any) = s"value: ${x match {
    case 1 => "one"
    case _ => "other"
  }} and more"
  def multiLineIf(b: Boolean) = s"a${if b then {
    val y = 1
    y
  } else 2}b"
}

object Tuples {
  case class Known(instruction: Int, method: String, owner: String, callee: Int, args: List[Int], height: Int)
  case class Unknown(instruction: Int, method: String, owner: String, warning: String)
  val calls = collection.mutable.ArrayBuffer[(Int, Any)]()
  def add(call: Int, callee: Either[String, Int]) =
    calls += (call, callee.fold(
      w => Unknown(instruction = call, method = "methodNode", owner = "definingClass", warning = w),
      c => Known(instruction = call, method = "methodNode", owner = "definingClass", callee = c, args = Nil, height = 0)
    ))
  val pair = (1, { val x = 2; x * x })
}

object Comprehensions {
  def ok(x: Int) = x > 0
  def syms(xss: List[List[Int]]) =
    for
      xs <- xss.toSet
      x <- xs.filter(x =>
        ok(x)
        && x != Int.MaxValue && x != Int.MinValue
        && x.toString.length < 10 && x.toString.length > 2)
      if ok(x)
    yield x
}

object PartialFunctionArgs {
  class TypeMap { def apply(tp: Int): Int = tp; def mapOver(tp: Int) = tp }
  class TreeTypeMap(typeMap: TypeMap, treeMap: PartialFunction[String, String]) { def apply(t: String) = t }
  def f(t: String) = new TreeTypeMap(
    typeMap = new TypeMap {
      override def apply(tp: Int): Int = tp match
        case 1 => 2
        case _ => mapOver(tp)
    },
    treeMap = {
      case "a" => "b"
      case tree => tree
    })(t)
  def g(f: PartialFunction[Int, Int], xs: Int*) = f(1)
  def h = g({ case x => x }, 1, 2)
}

object ConstructorModifiers {
  class A private (x: Int)
  class B[T] private[ConstructorModifiers] (val y: T)
  case class C protected (z: Int)
}

object ImportsExports {
  object A { object B { val x = 1 }; val y = 2 }
  export A.B.x
  export A.y as z
  export A.B as D
  import A.B as E
  class F { val g = A; import this.g.y as w; def h = w }
}

object TrailingUnderscores {
  abstract class Foo__ { type I_ ; def f_ : I_ ; val v_ : Int = 1 }
  def g(y_ : Int) = (y_ : Int)
}

object QualifiedSuper {
  class P { def f = 1 }
  class C extends P { override def f = C.super.f + 1 }
}

object OpenClasses {
  class Plain
  final class Fin
  sealed class Sea
  case class Cas(x: Int)
  private class Priv
  private[OpenClasses] class PrivEnclosing
  private[somepkg] class PrivPackage
  def local = { class Local; new Local }
}

object PairWithPartialFunction {
  val byKey: Map[Int, Any => Int] = Map(
    1 -> { case s: String => s.length }
  )
  val pair = 1 -> 2
}

object ReferenceComparisons {
  def f(x: AnyRef, y: AnyRef, b: Boolean) = {
    val a = x eq y
    val c = x ne null
    val d = !(x eq y) && b
    val e = (x eq y) == b
    val g = x.toString + "a" eq y
    (a, c, d, e, g)
  }
}
