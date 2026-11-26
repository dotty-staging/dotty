object Test extends App:
    match List(1, 2, 3):
    case Seq(x, y, z): println(x * y * z)
