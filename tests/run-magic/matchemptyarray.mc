object Test extends App:
    match Array[String]():
    case Array() as x: println(x.toList.toString())
