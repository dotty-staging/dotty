enum B(val gravity: Double)(val isItGood: Boolean) extends Foo1:
    case EARTH extends B(9.8)(True)
    case JUPITER extends B(100)(True)
    case MOON extends B(4.3)(True)
    case Foo extends B(10)(True), Bar
