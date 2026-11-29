class Foo[A](val x: String)
class Bar[A](x: String) extends Foo[A](x)

object Test:
    witness def anyRefFoo[A <: AnyRef]: Foo[A] = new Foo("anyRefFoo")
    witness def fooFoo[A]: Foo[Foo[A]] = new Foo("fooFoo")
    witness def barFoo[A]: Bar[Foo[A]] = new Bar("barFoo")
    def getFooFoo(using ev: Foo[Foo[Int]]) = ev
    def main(args: Array[String]): Unit = println(getFooFoo.x)
