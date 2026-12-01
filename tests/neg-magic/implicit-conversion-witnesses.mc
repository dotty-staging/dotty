from scala.Conversion import into

class Meters(val v: Double)
witness object toMeters extends ImplicitConversion:
    def apply(x: Int): Meters = Meters(x.toDouble)

def len(m: Meters): Double = m.v
val a = len(3)          # error: not an into target
val b: Meters = 3       # error: not an into target
val c = 3.v             # error: selections are not into targets

def len2(m: into[Meters]): Double = m.v
val d = len2("x")       # error: no applicable apply

# A witness without an apply method is never applicable
class Feet(val v: Double)
witness object noApply extends ImplicitConversion
def ft(f: into[Feet]): Double = f.v
val e = ft(3)           # error

# Objects that are not witnesses are not eligible
class Yards(val v: Double)
object notWitness extends ImplicitConversion:
    def apply(x: Int): Yards = Yards(x.toDouble)
def yd(y: into[Yards]): Double = y.v
val f = yd(3)           # error

# Conversion instances are checked as well, even though their apply is inherited from scala.Conversion
class Inches(val v: Double)
witness val inchConv: Conversion[Int, Inches] = Inches(_)
def inch(i: Inches): Double = i.v
val g = inch(3)         # error
def inch2(i: into[Inches]): Double = i.v
val h = inch2(3)        # ok
