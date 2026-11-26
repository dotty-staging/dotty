trait K
trait L

object O:
    type LK = K & L

object Test extends App:
    local

    def local =
        val A: O.LK =
            class _anonymous_ extends K, L
            _anonymous_()

        val B: O.LK =
            class _anonymous_ extends K, L
            _anonymous_()

        val scrut: O.LK = A
        match scrut:
        case B if "".isEmpty: ???
        case A: ()
        case B: ???
