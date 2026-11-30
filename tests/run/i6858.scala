import scala.Conversion.into

object Test extends App {
  inline def foo(ys: Int*): Unit = bar(ys*)
  def bar(ys: Int*) = ()
  def baz(ys: Seq[Int]) = ()

  val xs: Array[Int] = new Array[Int](3)
  foo(xs*)

  val ys: into[Seq[Int]] = new Array[Int](3)
  foo(ys.underlying*)
  baz(ys.underlying)
}
