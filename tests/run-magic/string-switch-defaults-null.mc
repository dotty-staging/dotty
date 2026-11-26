from .annotation import switch

object Test:
    def test(s: String): Int =
        match (s: @switch):
        case "1": 0
        case None: -1
        case _: s.toInt

    def main(args: Array[String]): Unit =
        println(test("2"))
        println(test(None))
