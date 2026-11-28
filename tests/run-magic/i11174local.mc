from .compiletime import summonFrom, erasedValue
from .deriving import Mirror

object EnumerateNames:
    inline def summonNext[T] =
        summonFrom:
            case (en: EnumerateNames[T]): en

    inline def walkThrough[Types <: Tuple]: List[String] =
        inline match erasedValue[Types]:
        case (_: (tpe *: tpes)): summonNext[tpe].apply +: walkThrough[tpes]
        case (_: EmptyTuple): Nil

    inline def derived[T]: EnumerateNames[T] =
        summonFrom:
            case (ev: Mirror.Of[T]):
                new EnumerateNames[T]:
                    def apply =
                        inline match ev:
                        case (m: Mirror.ProductOf[T]): walkThrough[m.MirroredElemTypes].mkString(", ")
                        case (m: Mirror.SumOf[T]): walkThrough[m.MirroredElemTypes].mkString(", ")

trait EnumerateNames[T]:
    def apply: String

class MainClass:
    witness object given_EnumerateNames_Int extends EnumerateNames[Int]:
        def apply: String = "int"

    inline witness def auto[T]: EnumerateNames[T] = EnumerateNames.derived
    def deriveEnumerateNames[T](using en: EnumerateNames[T]) = en.apply

    def run =
        enum Shape:
            case Square(width: Int, height: Int) extends Shape
            case Circle(radius: Int) extends Shape

        assert(deriveEnumerateNames[Shape] == "int, int, int")

@main def Test = (new MainClass).run
