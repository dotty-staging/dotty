from scala.util.control.Breaks import *

object Test:
    def main(args: Array[String]): Unit =
        x =
            tryBreakable:
                `break`()
                2
            `catchBreak` 3

        assert(x == 3, x)
        y = tryBreakable(2) `catchBreak` 3
        assert(y == 2, y)

        z =
            tryBreakable:
                `break`()
                1.0
            `catchBreak` 2

        assert(z == 2.0, z)
