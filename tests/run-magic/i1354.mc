# scalajs: --skip
# (because scala.js has special semantics for numbers)

object Test:
    def foo(a: Int | Double) =
        match a:
        case (a: (Float | Boolean)): 1
        case _: 0

    def typeTest(a: Int | Double) = a.isInstanceOf[Float | Boolean]  # false
    def typeCast(a: Int | Double) = a.asInstanceOf[Float | Boolean]  # no error

    def main(args: Array[String]): Unit =
        println(foo(4))
        println(typeTest(4))
        println(typeCast(5))
        match Boolean.box(True):
        case (a: (Float | Boolean)): println(1)
        case _: println(0)
        println(Boolean.box(True).isInstanceOf[Float | Boolean])
        println(Boolean.box(True).asInstanceOf[Float | Boolean])
