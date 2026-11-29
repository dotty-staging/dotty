from scala.annotation import threadUnsafe

trait LazyTrait:
    private val a = "A"
    @threadUnsafe lazy val l0 = a
