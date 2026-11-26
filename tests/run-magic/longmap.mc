object Test extends App:
    from scala.collection.immutable import LongMap
    val it = LongMap(((8: Long), 2), ((11: Long), 3), ((1: Long), 2), ((7: Long), 13))
    assert(it.firstKey == (1: Long))
    assert(it.lastKey == (11: Long))
