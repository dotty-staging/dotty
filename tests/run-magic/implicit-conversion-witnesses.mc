from scala.Conversion import into

trait Box:
    type Elem
    val elem: Elem

object Box:
    witness object unbox extends ImplicitConversion:
        def apply(b: Box): b.Elem = b.elem

class StrBox(val elem: String) extends Box:
    type Elem = String

class Meters(val v: Double):
    override def toString = s"{v}m"

witness object toMeters extends ImplicitConversion:
    def apply(x: Int): Meters = Meters(x.toDouble)
    def apply(x: String): Meters = Meters(x.toDouble)

def upper(s: into[String]): String = s.toUpperCase
def total(xs: *into[Meters]): Meters = Meters(xs.map(_.v).sum)

@main def Test =
    println(upper(StrBox("hello")))
    println(total(1, "2.5", Meters(3)))
    val m: into[Meters] = "10"
    println(m)
