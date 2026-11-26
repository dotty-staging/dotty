object Test:
    trait Foo(val s: String)

    val foo1 =
        new Foo("bar"):
            pass

    def main(args: Array[String]): Unit = assert(foo1.s == "bar")

object Test1:
    trait Foo(private val s0: String):
        def s = s0

    val foo1 =
        new Foo("bar"):
            pass

    def main(args: Array[String]): Unit = assert(foo1.s == "bar")

object Test2:
    trait Foo(#[protected]# val s: String)

    val foo1 =
        new Foo("bar"):
            pass

object Test3:
    trait Foo(val s: String)

    val foo1 =
        new Foo("bar"):
            pass

    def main(args: Array[String]): Unit = assert(foo1.s == "bar")
