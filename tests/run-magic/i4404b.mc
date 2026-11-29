# scalajs: --skip

from java.lang.reflect import Modifier

object Test:
    val x =
        class Foo
        new Foo

    def main(args: Array[String]) =
        m = x.getClass.getModifiers
        println(Modifier.isPrivate(m))
        println(Modifier.isFinal(m))
