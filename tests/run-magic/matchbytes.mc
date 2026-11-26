object Test extends App:
    val x =
        match (1: Byte):
        case 2: println(2)
        case 1: println(1)
        case _: println("????")
