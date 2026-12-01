from scala.Conversion import into
open class Meters(open val v: Double)
open class Shown(open val s: String)

trait Show[T]:
    def show(x: T): String

object Conversions:
    witness object intToMeters extends ImplicitConversion:
        def apply(x: Int): Meters = new Meters(x.toDouble)

    witness object toShown extends ImplicitConversion:
        """ A conversion with a type parameter and an implicit parameter"""
        def apply[T](x: T)(using s: Show[T]): Shown = new Shown(s.show(x))

    @deprecated("use Meters directly", "1.0") private witness object stringToMeters extends ImplicitConversion:
        """ Parses a string.
            The result is in meters.
        """
        def apply(s: String): Meters =
            d = s.toDouble
            new Meters(d)

    witness object boolToMeters extends ImplicitConversion:
        inline def apply(b: Boolean): Meters = new Meters(if (b): 1 else: 0)

    def len(m: into[Meters]): Double = m.v
    val a = len(3)

open class OpenOwner:
    witness object boolToShown extends ImplicitConversion:
        def apply(b: Boolean): Shown = new Shown(b.toString)
