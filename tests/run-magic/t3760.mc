object Test:
    def main(args: Array[String]): Unit =
        local:
            it = Iterable(1, 2).iterator
            xs = it.toList
            assert(it.isEmpty)
        local:
            it = Iterator(1, 2)
            xs = it.to(LazyList).toList
            assert(it.isEmpty)
