object Test extends App:
    def matchesNull[T](mightBeNull: Array[T]): Boolean =
        match mightBeNull:
        case None: True
        case x: False

    val nullArray: Array[String] = None
    println(matchesNull(nullArray))
