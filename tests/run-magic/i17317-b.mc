object foo:
    object HelloGen:
        println("hello world")

    val Hello = HelloGen

from .foo import Hello

object Test:
    def main(args: Array[String]): Unit = (Hello: Unit)
