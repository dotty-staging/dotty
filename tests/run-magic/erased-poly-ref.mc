#> using options -language:experimental.erasedDefinitions

object Test:
    def main(args: Array[String]): Unit = fun(foo(bar(5))(bar(6)))
    def fun(a: Int): Unit = println("fun")
    inline def foo[P](x: Int)(y: Int): Int = 0
    inline def bar(x: Int) = x
