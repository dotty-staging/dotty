from scala.annotation import threadUnsafe

object LazyNullable2:
    private val a = "A"
    @threadUnsafe lazy val l0 = a  # null out a
