object Foo:
    def apply(x: String) = new Foo(x)

class Foo(name: String)
case object Bar extends Foo("Bar")
case class Baz() extends Foo("Baz")

object Test extends App:
    match Foo("Bar"):
    case Bar: println("What?")
    case _: println("OK")
    match Foo("Baz"):
    case Baz(): println("What?")
    case _: println("OK")
