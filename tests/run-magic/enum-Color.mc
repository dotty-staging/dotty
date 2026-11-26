enum Color:
    case Red, Green, Blue
    class Color  # Just to throw a spanner in the works

object Test:
    def main(args: Array[String]) =
        for color in Color.values:
            println(s"{color}: {color.toString}")
            assert(Color.valueOf(color.toString) `eq` color)
            from .Color import *
            match color:
            case Red | Green | Blue: ()
