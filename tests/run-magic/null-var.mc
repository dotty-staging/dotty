# scalajs: --skip

object Test:
    def main(args: Array[String]): Unit =
        f = new Foo
        println(f.foo)
        f.foo
        f.foo :=
            println("foo3")
            None
        println(f.foo)
        assert(not f.getClass.getDeclaredFields.exists(_.getName.startsWith("foo")), "field foo not erased")

class Foo:
    var foo: Null :=
        println("foo")
        None

    foo :=
        println("foo2")
        None
