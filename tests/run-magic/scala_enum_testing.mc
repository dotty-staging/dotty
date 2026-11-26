from scala.util import NotGiven
from scala.compiletime import *
from scala.deriving import Mirror

enum Color:
    case Red, Green, Blue
end Color

object Test:
    def main(args: Array[String]): Unit =
        summon[Mirror.Of[{Color.Red}]]
        summon[Mirror.Of[Color]]
        summon[Mirror.ProductOf[{Color.Red}]]
        summon[Mirror.SumOf[Color]]
