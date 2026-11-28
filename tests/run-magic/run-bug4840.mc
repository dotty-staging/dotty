object Test:
    def g(x: Boolean): Option[String] = if (x): Some("booya") else: `None`

    def f1() =
        g(True).traverse: x =>
            yield:
                match g(False):
                case Some(_): sys.error("")
                case `None`: 5

    def f2() =
        g(True).traverse: x =>
            for y in g(True):
                for z in g(True):
                    yield:
                        g(True).traverse: x =>
                            for y in g(True):
                                for z in g(True):
                                    yield:
                                        g(True) `map` local:
                                            _ =>
                                                match (None: Any):
                                                case Some(x: Int): x
                                                case _: 5

    def main(args: Array[String]): Unit =
        println(f1())
        println(f2())
