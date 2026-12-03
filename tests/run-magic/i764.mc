abstract class A:
    def foo: Int

trait B:
    def foo = 2

object Test extends A, B:
    def main(args: Array[String]): Unit = self.foo
