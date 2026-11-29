# scalajs: --skip

class Wrapper(val value: Int)
class Foo(val x: Int)

class Test:
    def foo(wrapper: Wrapper): Unit =
        new Foo(wrapper.value):
            pass

object Test extends App:
    def foo(wrapper: Wrapper): Foo =
        new Foo(wrapper.value):
            pass

    def printFields(obj: Any) =
        println(obj.getClass.getDeclaredFields.map(_.toString).sorted.toList.mkString("\n"))

    printFields(foo(new Wrapper(1)))
