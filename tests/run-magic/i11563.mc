from scala.compiletime import constValue, erasedValue, summonInline
from scala.deriving import Mirror

trait Printer[T]:
    def format: String

witness object given_Printer_String extends Printer[String]:
    def format: String = "String"

inline witness def given_Printer_T[T](using mirror: Mirror.ProductOf[T]): Printer[T] =
    Printer.derived[T]

object Printer:
    inline def apply[T](using printer: Printer[T]): Printer[T] = printer

    inline def derived[T](using mirror: Mirror.ProductOf[T]): Printer[T] =
        params = summonPrinters[mirror.MirroredElemTypes]
        new Printer[T]:
            def format: String = params.map(p => p.format).mkString(",")

inline def summonPrinters[Types <: Tuple]: Seq[Printer[?]] =
    inline match erasedValue[Types]:
    case (_: EmptyTuple): Seq.empty
    case (_: (v *: vs)): summonInline[Printer[v]] +: summonPrinters[vs]

case class Simple(name: String)

object Test:
    def main(args: Array[String]): Unit =
        assert(Printer[String].format == "String")
        assert(Printer[Simple].format == "String")
