class A
class B

trait Foo:
    def foo: A ?=> B ?=> Int

class Foo1 extends Foo:
    def foo: A ?=> B ?=> Int = 1

class Foo2 extends Foo1:
    override def foo: A ?=> B ?=> Int = 2

trait Foo3 extends Foo:
    override def foo: A ?=> B ?=> Int = 3

class Bar[T]:
    def bar: A ?=> T = None.asInstanceOf[T]

class Bar1 extends Bar[B ?=> Int]:
    override def bar: A ?=> B ?=> Int = 1

object Test:
    def testFoo() =
        witness val a = new A
        witness val b = new B
        assert((new Foo1).foo == 1)
        assert((new Foo2).foo == 2)
        assert:
            new Foo3:
                pass
            .foo == 3

    def testBar() =
        witness val a = new A
        witness val b = new B
        assert((new Bar).bar == None)
        assert((new Bar1).bar == 1)

    def main(args: Array[String]): Unit =
        testFoo()
        testBar()
