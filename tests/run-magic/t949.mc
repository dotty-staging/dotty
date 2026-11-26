object Test extends App:
    private def f =
        new T:
            val state = State.A

    private object State extends Enumeration:
        val A = Value
        val B = Value

    f

trait T
