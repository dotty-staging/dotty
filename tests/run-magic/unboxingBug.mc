object Test extends App:
    println(identity(("a": Char)).toInt)
    println(ord("a"))
    println(identity(("a": Char)).asInstanceOf[Int])
    println(("a": Char).asInstanceOf[Int])
    println(identity(1).asInstanceOf[Int])
    println(1.asInstanceOf[Int])
