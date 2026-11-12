object Test:
    def main(args: Array[String]): Unit =
        assert(matchPair(1))
        assert(not matchPair(2))

    def matchPair(i: Int) =
        match (i, "abc"):
        case self.option1: True
        case _: False

    val option1: (Int, String) = (1, "abc")
