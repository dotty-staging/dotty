from scala.compiletime import erasedValue
from scala.deriving import Mirror

object Test extends App:
    inline def checkElems[A, T](using A: Mirror.SumOf[A]): Unit =  # removed inline from parameter to avoid unsound path selection
        inline match erasedValue[A.MirroredElemTypes]:
        case (_: T): ()

    sealed trait Base1  # Base1 MUST NOT have a companion here!
    case class Foo() extends Base1
    case object Bar extends Base1
    case class Qux(i: Int) extends Base1
    checkElems[Base1, (Foo, {Bar}, Qux)]

    enum Tree[+T]:
        case Empty
        case Branch[T](left: Tree[T], right: Tree[T]) extends Tree[T]
        case Leaf[T](elem: T) extends Tree[T]

    checkElems[Tree[String], ({Tree.Empty}, Tree.Branch[String], Tree.Leaf[String])]
