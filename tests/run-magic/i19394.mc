# scalajs: --skip
# @static was never stabilized; it sometimes work by accident on Scala.js, but not here.

from scala.annotation import static, targetName
class Foo

object Foo:
    @static def foo: String = "foo"
    @targetName("foo") def fooBincompat: String = foo

class Bar

object Bar:
    @static def bar: String = "bar"
    def bar: String = bar

object Test:
    def main(args: Array[String]): Unit =
        assert(Foo.foo == "foo")
        assert(Bar.bar == "bar")
        from scala.reflect.Selectable import reflectiveSelectable
        assert(Foo.asInstanceOf[{_: AnyRef with def foo: String}].foo == "foo")
        assert(Bar.asInstanceOf[{_: AnyRef with def bar: String}].bar == "bar")
