# scalajs: --skip

object Test:
    def main(args: Array[String]): Unit =
        f = new Foo
        println(f.foo)
        println(f.foo)
        assert(not f.getClass.getDeclaredFields.exists(_.getName.startsWith("foo")), "field foo not erased")

class Foo:
    val foo: Null =
        println("foo")
        None
