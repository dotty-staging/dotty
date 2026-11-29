object Test:
    def main(args: Array[String]): Unit =
        classOf[C].getDeclaredMethods.map(_.toString).sorted.foreach(println)
