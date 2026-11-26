class A

trait B:
    val self: A
    private val _self_ : {self} = self
    def test: Unit = println(Symbol("blubber"))

object Test extends A, B:
    def main(args: Array[String]): Unit = test
