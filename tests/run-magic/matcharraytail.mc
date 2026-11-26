object Test extends App:
    match Array("foo", "bar", "baz"):
    case Array("foo", *bar) as x:
        println(x.toList.toString)
        println(bar.toString)
    case Array(x, y, z): println("shouldn't have fallen through")
    case _: println("default case?!")
