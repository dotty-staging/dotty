object Test:
    def f(xs: List[Any]) = [key for case (dummy: String) as key in xs]

    def main(args: Array[String]): Unit =
        f("abc" :: Nil) `foreach` println
        f(5 :: Nil) `foreach` println
