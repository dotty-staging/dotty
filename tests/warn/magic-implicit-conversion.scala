import scala.Conversion.into

class Meters(val v: Double)
given toMeters: magic.ImplicitConversion with
  def apply(x: Int): Meters = Meters(x.toDouble)

def len(m: into[Meters]): Double = m.v
val a = len(3) // ok

def len2(m: Meters): Double = m.v
val b = len2(3) // warn
