object Test:
    def main(args: Array[String]): Unit =
        from scala.collection.immutable import TreeSet
        mainSet = TreeSet(*(1 `to` 5))
        var compareCalled := False
        smallerSet = TreeSet(*(2 `to` 4))(using Ordering[Int].reverse)
        println(mainSet.mkString(","))
        println(smallerSet.mkString(","))
        println(smallerSet.subsetOf(mainSet))
