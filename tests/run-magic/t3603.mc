object Test:
    def main(args: Array[String]): Unit =
        from .collection.immutable import *
        intmap = IntMap((1, 1), (2, 2))

        intres =
            intmap.map:
                case (a, b): (a, b.toString)

        assert(intres.isInstanceOf[IntMap[?]])
        longmap = LongMap(((1: Long), 1), ((2: Long), 2))

        longres =
            longmap.map:
                case (a, b): (a, b.toString)

        assert(longres.isInstanceOf[LongMap[?]])
