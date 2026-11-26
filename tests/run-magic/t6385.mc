object Test:
    def main(args: Array[String]): Unit =
        val y: AA[Int] = C(2)
        val c: Int = y.x.y
        assert(c == 2)

trait AA[T] extends Any:
    def x: C[T]

case class C[T](y: T) extends AnyVal, AA[T]:
    def x = self
