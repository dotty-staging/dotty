from scala.Conversion import into

# Dependent result type; conversion found in the companion of the source type
trait Box:
    type Elem
    val elem: Elem

object Box:
    witness object unbox extends ImplicitConversion:
        def apply(b: Box): b.Elem = b.elem

class IntBox(val elem: Int) extends Box:
    type Elem = Int

def takeInt(x: into[Int]): Int = x
val a = takeInt(IntBox(3))

# Conversion found in the companion of the target type
class Celsius(val deg: Double)
object Celsius:
    witness object fromInt extends ImplicitConversion:
        def apply(x: Int): Celsius = Celsius(x.toDouble)

def temp(c: into[Celsius]): Double = c.deg
val b = temp(20)

# Overloaded apply
class Meters(val v: Double)
witness object toMeters extends ImplicitConversion:
    def apply(x: Int): Meters = Meters(x.toDouble)
    def apply(x: String): Meters = Meters(x.toDouble)

def len(m: into[Meters]): Double = m.v
val c1 = len(3)
val c2 = len("4.5")

# into in varargs and by-name parameters
def total(xs: *into[Meters]): Double = xs.map(_.v).sum
val d1 = total(1, 2, "3")
def lazily(x: => into[Meters]): Double = x.v
val d2 = lazily(5)

# Polymorphic apply
class Wrapped[T](val x: T)
witness object wrap extends ImplicitConversion:
    def apply[T](xs: List[T]): Wrapped[T] = Wrapped(xs.head)

def unwrap(w: into[Wrapped[String]]): String = w.x
val e = unwrap(List("a", "b"))

# apply with a using clause
class Rendered(val s: String)
trait Show[T]:
    def show(x: T): String
witness object ShowInt extends Show[Int]:
    def show(x: Int) = s"int {x}"

witness object render extends ImplicitConversion:
    def apply[T](x: T)(using s: Show[T]): Rendered = Rendered(s.show(x))

def out(r: into[Rendered]): String = r.s
val f = out(42)

# Conversion produced by a witness def with a context parameter
class Shown(val s: String)
class ShowConv[T](using s: Show[T]) extends ImplicitConversion:
    def apply(x: T): Shown = Shown(s.show(x))
witness def showConv[T](using Show[T]): ShowConv[T] = ShowConv[T]()

def shown(r: into[Shown]): String = r.s
val g = shown(42)

# into target in a val definition
val h: into[Meters] = 7

# Overlapping witnesses are compared by their apply methods: the one taking Int wins
class Feet(val v: Double)
witness object intToFeet extends ImplicitConversion:
    def apply(x: Int): Feet = Feet(x.toDouble)
witness object doubleToFeet extends ImplicitConversion:
    def apply(x: Double): Feet = Feet(x)

def feet(f: into[Feet]): Double = f.v
val i1 = feet(3)
val i2 = feet(3.5)

# An extension method is preferred over a witness that converts to a type with that member
object Syms:
    class Denot(val owner: Int)
    class Sym:
        def denot = Denot(1)
    object Sym:
        extension (sym: Sym) def owner: Int = sym.denot.owner
    witness object toDenot extends ImplicitConversion:
        def apply(sym: Sym): Denot = sym.denot

def owner(s: Syms.Sym) = s.owner
