case class Foo(private x: Int, y: Option[Int], z: Boolean)

object Test extends App:
    def foo(x: Foo) =
        match x:
        case Foo(x, Some(y), z): y
        case Foo(x, y, z): 0

    val x = Foo(1, Some(2), False)
    println(foo(x))

    def bar(x: Foo) =
        match x:
        case Foo(x, Some(y), z): y
        case Foo(x, `None`, z): 0

    println(bar(x))
