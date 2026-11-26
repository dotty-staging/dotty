from scala.reflect import TypeTest

sealed trait Foo:
    type X
    type Y <: X
    def x: X
    def f(y: Y) = println("ok")

    witness val given_TypeTest_X_Y: TypeTest[X, Y] =
        new TypeTest:
            def unapply(x: X): Option[{x} & Y] = Some(x.asInstanceOf[{x} & Y])

    object Z:
        def unapply(arg: Y): Option[Int] = Some(9)

object Test:
    def main(args: Array[String]): Unit =
        test:
            new Foo:
                type X = Int
                type Y = Int
                def x: X = 1

    def test(foo: Foo): Unit =
        match foo.x:
        case foo.Z(i) as x:  # `x` is refined to type `foo.Y`
            foo.f(x)
            println(i)
