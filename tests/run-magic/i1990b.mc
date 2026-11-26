trait A:
    private val _self_ : {self} = self

    class Foo:
        inline def inlineMeth: Unit = println(_self_)

case class A2() extends A:
    case class C() extends Foo, A
    val c = new C
    (new c.Foo).inlineMeth

object Test:
    def main(args: Array[String]): Unit = new A2
