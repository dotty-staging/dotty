trait K
trait L

object O:
    type LK = K & L

    val A: LK =
        class _anonymous_ extends K, L
        _anonymous_()

    val B: LK =
        class _anonymous_ extends K, L
        _anonymous_()

object Test extends App:
    val scrut: O.LK = O.B
    match scrut:
    case O.A: ???
    case O.B: ()  # spurious unreachable
