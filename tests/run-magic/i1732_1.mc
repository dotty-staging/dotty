object Test:
    from scala.util.control import Breaks
    def main(args: Array[String]): Unit = Breaks.breakable(Breaks.`break`)
