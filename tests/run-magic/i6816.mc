trait Bar

trait Foo:
    def ==(that: Foo)(#[implicit]# b: Bar): Boolean = ???

case class FooCC(f: Foo)

object Test:
    def main(args: Array[String]): Unit =
        foo1 =
            new Foo:
                pass
        foo2 =
            new Foo:
                pass
        assert(FooCC(foo1) == FooCC(foo1))
        assert(FooCC(foo1) != FooCC(foo2))
