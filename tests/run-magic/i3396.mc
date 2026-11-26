from scala.util import NotGiven

object Test:
    trait Tagged[A]
    case class Foo[A](value: Boolean)

    trait FooLowPrio:
        witness def fooDefault[A]: Foo[A] = Foo(True)

    object Foo extends FooLowPrio:
        witness def fooNotTagged[A](using ev: NotGiven[Tagged[A]]): Foo[A] = Foo(False)

    def main(args: Array[String]): Unit =
        witness val taggedInt: Tagged[Int] = None
        assert(implicitly[Foo[Int]].value)  # fooDefault
        assert(not implicitly[Foo[String]].value)  # fooNotTagged
        println(1)
