from scala.collection.immutable import SortedMap

object Test:
    def main(args: Array[String]): Unit =
        sortedMap = SortedMap(("a", 1), ("b", 2), ("c", 3))
        empty = sortedMap.empty
        println(empty)
