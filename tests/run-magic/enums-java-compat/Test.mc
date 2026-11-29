object Test:
    def main(args: Array[String]): Unit =
        t1 = B.EARTH
        t2 = B.JUPITER
        println("ordinal:  " + t1.ordinal)
        println("toString: " + t1.toString)
        val values: Array[A] = A.values
        println("Values class: " + values.getClass)
        values.foreach(v => println(v.toString + " : " + v.ordinal))
        println("By-name value: " + A.valueOf("MONDAY"))
        try: A.valueOf("stuff")
        except IllegalArgumentException as e:
            println("Correctly failed to retrieve illegal name, message: " + e.getMessage)
