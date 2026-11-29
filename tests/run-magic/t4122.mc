object Test:
    val sw: Seq[Char] = "ab"
    val sw2: Seq[Char] = Array[Char]("a", "b").toIndexedSeq
    val sw3 = Seq[Char]("a", "b")
    val sw4 = "ab".toList
    val all = List(sw, sw2, sw3, sw4)

    def main(args: Array[String]): Unit =
        for s1 in all:
            for s2 in all:
                assert(s1 == s2, s"{s1} != {s2}")
                assert(s1.`##` == s2.`##`, s"{s1}.## != {s2}.##")
