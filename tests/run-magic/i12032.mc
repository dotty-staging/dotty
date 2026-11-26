# https://github.com/scala/scala3/issues/12032
class Foo(val strings: Seq[String]) extends FooLowPriority

trait FooLowPriority:
    val self: Foo
    private val _self_ : {self} = self

    @scala.annotation.targetName("appendFromProducers") def append(v: String): Foo =
        new Foo(v +: _self_.strings)

trait FooBar:
    val self: Foo
    private val _self_ : {self} = self

    @scala.annotation.targetName("appendFromProducers") override def append(v: String): Foo =
        new Foo(_self_.strings :+ v)

object Foo:
    type Bar = Foo & FooBar

    def bar(vs: *String): Bar =
        class _anonymous_ extends Foo(vs), FooBar
        _anonymous_()

@main def Test() = Foo.bar("foo").append("bar").strings.foreach(println)
