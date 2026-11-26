object Test:
    def main(args: Array[String]): Unit =
        it =
            List(1).iterator ++ local:
                println("Hello")
                Iterator.empty

        println(it.next())
        it.hasNext
        it.hasNext
        it.hasNext
