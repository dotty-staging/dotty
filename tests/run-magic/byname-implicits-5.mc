from scala.language import higherKinds

object Test extends App:
    var x := 0

    def foo(using y0: => Int): Int =
        x := 0
        y = y0  # side effect
        y * x

    witness lazy val bar: Int =
        x := 1
        23

    assert(foo == 23)
