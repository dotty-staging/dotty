object Test:
    def main(args: Array[String]): Unit =
        from scala.collection.immutable import *
        assert(IntMap.empty == HashMap.empty)
        assert(HashMap.empty == IntMap.empty)
        assert(LongMap.empty == HashMap.empty)
        assert(HashMap.empty == LongMap.empty)
        assert(IntMap.empty == LongMap.empty)
        assert(IntMap((1, 2)) == HashMap((1, 2)))
        assert(LongMap(((1: Long), 2)) == HashMap(((1: Long), 2)))
