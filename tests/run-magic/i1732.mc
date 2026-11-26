object Test:
    from scala.util.control import Breaks

    def brk(f: () => Unit): Unit =
        try: f()
        except NotImplementedError as ex: ()

    def main(args: Array[String]): Unit =
        brk(() => ???)
        Breaks.breakable(Breaks.`break`())
