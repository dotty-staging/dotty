trait Ord[T]:
  def compare(x: T, y: T): Int

trait Named(val name: String)

object Instances {
  /** An ordering for integers. */
  given intOrd: Ord[Int] with
    def compare(x: Int, y: Int) = x - y

  given listOrd[T](using elem: Ord[T]): Ord[List[T]] with
    def compare(x: List[T], y: List[T]) = 0

  given named: Named("n") with {}

  private given ops: AnyRef with
    extension (x: Int) def inc: Int = x + 1
    extension (s: String) def twice: String = s + s

  inline given inlined: Ord[Boolean] with
    def compare(x: Boolean, y: Boolean) = 0

  given alias: Ord[Long] = intOrd.asInstanceOf[Ord[Long]]
}
