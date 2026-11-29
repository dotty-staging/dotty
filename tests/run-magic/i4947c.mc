# scalajs: --skip

object Foo:
    inline def track[T](inline f: T): T =
        printStack("track")
        printStack("track")
        f

    def printStack(tag: String): Unit = println(tag + ": " + (new Exception).getStackTrace().apply(1))

object Test:
    from .Foo import *

    def main(args: Array[String]): Unit =
        track:
            printStack("main1")
            printStack("main2")
