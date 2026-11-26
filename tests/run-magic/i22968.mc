from scala.compiletime.testing import typeCheckErrors

object Test:
    def main(args: Array[String]): Unit = println(typeCheckErrors("enum Foo { case A }"))
