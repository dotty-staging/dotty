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
    private val `self`: {self} = self
    def foo = 2
    def bar = self.foo
    val baz = `self`.foo

class SelfD extends SelfC

trait Ord:
    type Self

object Givens:
    """An infix type as a parent"""
    witness object _anonymous_ extends (Int `is` Ord):
        def zero = 0

case class C(a: Int, b: String) derives CanEqual

object Main:
    def loop(xs: List[Int]): Unit =
        for x in xs:
            if x > 0:
                val y = x * 2
                for z in 1 `to` y: println(z)

    def comp(xs: List[Int]) = [x * x for x in xs if x % 2 == 0]

    def tryIt(): Int =
        try 1 / 0
        except ArithmeticException as e: 0
        except IllegalStateException | IllegalArgumentException: 1
        finally println("done")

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
    def nul = if x == 1: None else ()
    def unitBody(): Unit = ()
    var v: Int := 0

    def assign(): Unit =
        v += 1
        v := v * 2

    def eta = lambdas.map(id)
    def id(x: Int) = x
