from .Conversion import into

object Test extends App:
    inline def foo(ys: *Int): Unit = bar(*ys)
    def bar(ys: *Int) = ()
    val xs: Array[Int] = new Array[Int](3)
    foo(*xs)
    def toSeq(xs: into[Seq[Int]]): Seq[Int] = xs
    val ys: Seq[Int] = toSeq(new Array[Int](3))
    foo(*ys)
