class C(val p: Int, var q: Int, r: Int, private val s: Int):
  def f(x: Int) = x + 1
  val v = 1
  lazy val lv = 2
  var w = 3
  final def fin = 4
  private def priv = 5
  protected def prot = 7
  inline def inl = 8
  def abs: Int
  val absVal: Int
  override def toString = "C"
  implicit val iv: Int = 9
  given Int = 10
  @deprecated def annotated = 11
  def block =
    def local = 12
    val x = 13
    local + x

trait T:
  def t = 1
  val tv = 2
  def abs: Int

abstract class A:
  def a = 1

final class F(val p: Int):
  def f = 1

sealed class S:
  def s = 1

case class K(x: Int):
  def k = 1

object O:
  def o = 1
  class Inner(val i: Int):
    def inner = 1

enum E:
  case A, B
  def e = 1

private class P:
  def p = 1

object Outer:
  private[Outer] class Q:
    def q = 1

def local =
  class L:
    def l = 1
    class Nested:
      def n = 1
  new T:
    override def t = 2
