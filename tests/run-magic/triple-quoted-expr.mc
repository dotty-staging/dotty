class A:
    def f1 =
        x = 5
        "\nhi"

    def f2 =
        x = 5
        "hi"

    def f3 =
        x = 5
        "\nhi"

object Test:
    def main(args: Array[String]): Unit =
        x = new A
        from .x import *
        List(f1, f2, f3) `foreach` println
