abstract class Base[F[_], +A] {
  def f: Int
  type T[+X] = List[X]
  def this(x: Int) = this()
}

object Main {
  given Ordering[Base[List, Int]] = Ordering.by(_.f)
  trait U { abstract override def toString = "" }
  abstract case class AC(x: Int)
  implicit val i: Int = 3
  implicit def notAConversion(x: Int)(y: Int): String = (x + y).toString
  override implicit def overridingConversion(x: Int): String = x.toString
  implicit class RichInt(x: Int) { def twice = 2 * x }
  val a, b = 1
  var w: Int = _
  def local = { lazy val z = 1; z }
  def open(open: Int) = open
  def nested(x: Any) = s"${x match { case x: Int => x match { case 1 => "one" }; case _ => "" }}"
}

object ExportRenamedIdent {
  import scala.math as m
  export m as n
}

object OuterSuper {
  class P { def f = 1 }
  class C extends P { class D { def g = C.super.f } }
}

object CharLiteralType {
  val c: 'a' = 'a'
}
