object Test:
    private var count := 0

    def test(x: Int) =
        count += 1
        True

    object Foo:
        def unapply(x: Int): Option[Int] =
            count += 1
            Some(x)

    def main(args: Array[String]): Unit =
        res =
            List(1, 2).collect:
                case x if test(x): x

        assert(count == 2)
        count := 0

        res2 =
            List(1, 2).collect:
                case Foo(x): x

        assert(count == 2)
