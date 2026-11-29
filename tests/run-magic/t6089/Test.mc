object Test:
    def bippo(result: Boolean): Boolean = result

    def bungus(m: Foo): Boolean =
        bippo:
            match m:
            case Foo(2): bungus(m)

    def main(args: Array[String]): Unit =
        try: bungus(Foo(0))
        except MatchError as x: println(x)
