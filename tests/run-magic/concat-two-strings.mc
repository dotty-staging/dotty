object Test:
    """ This doesn't test that the optimization is working, only that
        nothing is exploding.
    """
    def f1(x: AnyRef) = "" + x
    def f2(x: Int) = "" + x
    def f3(x: Array[Char]) = "" + x
    def f4(x: List[Int]) = "" + x
    def f5(x: Any) = "" + x
    def f6(x: AnyVal) = "" + x

    def main(args: Array[String]): Unit =
        List(f1("a"), f2(5), f3(None), f3(Array("a")), f4(List(1)), f5(None), f6(55.0)) `mkString` ""
