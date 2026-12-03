from scala.language.experimental import modularity
from scala.language import future
sealed abstract class Foo(#[tracked]# val discriminator: String)
class Bar extends Foo("bar")
val bar: Foo = Bar()

object Test extends App:
    println(bar.discriminator)
