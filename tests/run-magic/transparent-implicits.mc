case class X()
case class Y()

object impl:
    witness val y: Y = new Y

object inlines:
    from .impl import *, witness *

    class C:
        witness val x: X = new X
        inline def f(): (X, Y) = (implicitly[X], implicitly[Y])

object Test:
    def main(args: Array[String]) =
        c = new inlines.C
        xy = c.f()
        println(xy)
