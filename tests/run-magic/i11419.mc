from .language.experimental import multiSpreads

object Test:
    def main(args: Array[String]): Unit =
        val arr: Array[String] = Array("foo")
        lst = List("x", *arr)
        println(lst)
