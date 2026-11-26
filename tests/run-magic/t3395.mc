object Test:
    def main(args: Array[String]): Unit =
        match Seq(""):
        case Seq(""): println("abc")
        case Seq(_, _, x): println(x)
        match Seq(1, 2, "def"):
        case Seq(""): println("abc")
        case Seq(_, _, x): println(x)
