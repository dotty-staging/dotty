object Test:
    def f =
        buf = new collection.mutable.ListBuffer[Int]
        buf ++= List(1, 2, 3)
        l = buf.toList
        buf `prependToList` List(4, 5, 6)
        l

    def main(args: Array[String]): Unit = println(f)
