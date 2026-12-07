trait Ord[T]:
    def compare(x: T, y: T): Int

trait Named(open val name: String)

object Instances:
    witness object intOrd extends Ord[Int]:
        """ An ordering for integers."""
        def compare(x: Int, y: Int) = x - y

    witness def listOrd[T](using elem: Ord[T]): Ord[List[T]] =
        new Ord[List[T]]:
            def compare(x: List[T], y: List[T]) = 0

    witness object named extends Named("n")

    private witness object ops extends AnyRef:
        extension (x: Int) def inc: Int = x + 1
        extension (s: String) def twice: String = s + s

    inline witness def inlined: Ord[Boolean] =
        new Ord[Boolean]:
            def compare(x: Boolean, y: Boolean) = 0

    witness val alias: Ord[Long] = intOrd.asInstanceOf[Ord[Long]]
