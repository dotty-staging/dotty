from scala.language import postfixOps

object Test:
    def main(args: Array[String]): Unit =
        x = (1 `to` 10).toSet
        y = x + 5
        z = y - 154321
        assert(x `eq` y)
        assert(x `eq` z)
