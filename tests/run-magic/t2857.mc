# scalajs: --skip --pending

object Test extends App:
    from .collection.mutable import *

    val m =
        class _anonymous_ extends HashMap[Int, Set[String]], MultiMap[Int, String]
        _anonymous_()

    m.addBinding(6, "Foo")
    m.removeBinding(6, "Foo")
    println(m.contains(6))
