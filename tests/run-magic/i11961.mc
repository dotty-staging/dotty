from scala.deriving import *
from scala.compiletime import erasedValue, summonInline

case class Simple(a: String, b: Boolean):
    derive Printable

case class SimpleT(a: (String, Boolean)):
    derive Printable

@main def Test: Unit =
    summon[Printable[Simple]].print  # Prints STRING BOOLEAN as expected
    summon[Printable[SimpleT]].print  # java.lang.ClassCastException: SimpleT$$anon$1 cannot be cast to scala.deriving.Mirror$Product

trait Printable[T]:
    def print: Unit

object Printable:
    witness object given_Printable_String extends Printable[String]:
        def print: Unit = println("STRING")

    witness object given_Printable_Boolean extends Printable[Boolean]:
        def print: Unit = println("BOOLEAN")

    def printProduct[T](p: Mirror.ProductOf[T], elems: => List[Printable[?]]): Printable[T] =
        new Printable[T]:
            def print: Unit = elems.foreach(_.print)

    inline witness def derived[T](using m: Mirror.Of[T]): Printable[T] =
        elemInstances = summonAllPrintable[m.MirroredElemTypes]
        inline match m:
        case (p: Mirror.ProductOf[T]): printProduct(p, elemInstances)
end Printable

inline def summonAllPrintable[T <: Tuple]: List[Printable[?]] =
    inline match erasedValue[T]:
    case (_: EmptyTuple): Nil
    case (_: (t *: ts)): summonInline[Printable[t]] :: summonAllPrintable[ts]
