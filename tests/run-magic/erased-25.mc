#> using options -language:experimental.erasedDefinitions

object Test:
    def main(args: Array[String]): Unit =
        val ds: Dataset = new Dataset
        println(ds.select(True).toString)

class Dataset:
    def select[A](c: Boolean): String = "abc"
