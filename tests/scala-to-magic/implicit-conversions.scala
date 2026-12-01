import scala.Conversion.into

class Meters(val v: Double)
class Shown(val s: String)
trait Show[T] { def show(x: T): String }

object Conversions {
  implicit def intToMeters(x: Int): Meters = new Meters(x.toDouble)

  /** A conversion with a type parameter and an implicit parameter */
  implicit def toShown[T](x: T)(implicit s: Show[T]): Shown = new Shown(s.show(x))

  /** Parses a string.
   *  The result is in meters.
   */
  @deprecated("use Meters directly", "1.0")
  private[this] implicit def stringToMeters(s: String): Meters = {
    val d = s.toDouble
    new Meters(d)
  }

  inline implicit def boolToMeters(b: Boolean): Meters = new Meters(if (b) 1 else 0)

  def len(m: into[Meters]): Double = m.v
  val a = len(3)
}

class OpenOwner {
  implicit def boolToShown(b: Boolean): Shown = new Shown(b.toString)
}
