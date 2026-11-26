object Test extends App:
    witness def _1: Long = (1: Long)
    witness def _2: Int = 0
    println(implicitly[AnyVal])
