object Test:
    @annotation.tailrec def bar(i: Int): Int =
        if (i == 0): 0
        else:
            try: raise new RuntimeException
            except Throwable: bar(i - 1)

    @annotation.tailrec def nestedTry1(i: Int): Int =
        if (i == 0): 0
        else:
            try: raise new RuntimeException
            except Throwable:
                try: ???
                except Throwable: nestedTry1(i - 1)

    def main(args: Array[String]): Unit =
        assert(bar(2) == 0)
        assert(nestedTry1(2) == 0)
