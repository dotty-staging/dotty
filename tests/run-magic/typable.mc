from scala.reflect import *

object Test:
    def main(args: Array[String]): Unit =
        assert(f[String])
        assert(not f[Int])

    def f[T: Typeable]: Boolean =
        match "abc":
        case (x: T): True
        case _: False
