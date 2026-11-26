object Test:
    def f1 = List(5, 10, None: String).`##`
    def f2(x: Any) = x.`##`
    def f3 = ((55, "abc", None: List[Int])).`##`

    def main(args: Array[String]): Unit =
        f1
        f2(None)
        f2(None: String)
        f3
        None.`##`
        (None: Any).`##`
        (None: String).`##`
