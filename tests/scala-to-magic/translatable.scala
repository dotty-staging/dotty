package foo.bar
package baz

import scala.collection.mutable
import scala.util.{Try, Success as S, *}
import scala.math.Ordering.given
import scala.math.{max as mx, given Ordering[?]}

abstract class Abs(x: Int) {
  protected def f: Int
  protected[bar] def g: Int
  final val l = 123L
  val fl = 1.5f
}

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

object Main {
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
}
