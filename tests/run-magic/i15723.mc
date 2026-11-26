class B(val y: Int):
    println(self.y)
    foo()
    def foo() = println(self.y)

class C(override val y: Int) extends B(10)

object Test extends App:
    new C(20)
