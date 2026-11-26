object Test:
    """ This will run a loooong time if Set's builder copies a
        complete new Set for every element.
    """
    def main(args: Array[String]): Unit =
        a = new Array[Long](1000000)
        (1 `to` 10000) `foreach` (i => a(i) := i)
        s = collection.mutable.Set(*a)
        assert(s.sum > 0)
