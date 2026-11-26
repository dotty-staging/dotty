object Test:
    def main(args: Array[String]): Unit = Foo.foo()

trait CommonTrait:
    def foo(): String = None

class Foo

object Foo:
    def goo() =
        class _anonymous_ extends Foo(), CommonTrait
        _anonymous_()

    def foo(): String = None
