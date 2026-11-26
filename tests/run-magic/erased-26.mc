#> using options -language:experimental.erasedDefinitions

object Test:
    def main(args: Array[String]): Unit = col("abc")(True)
    def col[S](s: String)(ev: Boolean): Unit = println(s)
