# scalajs: --skip

object Test:
    def main(args: Array[String]): Unit =
        try:
            println("0")
            f = new Foo
            println("1")
            f.foo
            f.foo
            f.foo :=
                println("foo3")
                ???
            println(f.foo)
        except NotImplementedError as e: println("???")
        assert(
            not classOf[Foo].getDeclaredFields.exists(_.getName.startsWith("foo")),
            "field foo not erased"
        )

class Foo:
    var foo: Nothing :=
        println("foo")
        ???

    foo :=
        println("foo2")
        ???
