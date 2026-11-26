object Test extends App:
    match ("foo": Any):
    case (x: Int): println("FAILED")
    case (x: String): println("OK " + x)
    case (x: String): println("FAILED")
