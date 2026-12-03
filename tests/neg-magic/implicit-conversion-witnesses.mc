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

# Inside the object that defines a witness, the witness is in lexical scope. Since a
# selection is not an into target, the witness is not a candidate for it, so the
# extension method in the implicit scope of the qualifier is found, as it is outside
# of the object, see tests/pos-magic/implicit-conversion-witnesses.mc.
object Syms:
    class Denot(val owner: Int)
    class Sym:
        def denot = Denot(1)
        def ownerInside = self.owner    # ok
    object Sym:
        extension (sym: Sym) def owner: Int = sym.denot.owner
    witness object toDenot extends ImplicitConversion:
        def apply(sym: Sym): Denot = sym.denot
    def owner(s: Sym) = s.owner         # ok

def ownerOutside(s: Syms.Sym) = s.owner  # ok
