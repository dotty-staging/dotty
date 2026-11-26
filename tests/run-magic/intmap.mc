object Test extends App:
    from scala.collection.immutable import IntMap
    val it = IntMap((8, 2), (11, 3), (1, 2), (7, 13))
    assert(it.firstKey == 1)
    assert(it.lastKey == 11)
