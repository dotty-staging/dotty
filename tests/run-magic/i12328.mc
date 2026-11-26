from scala.deriving import Mirror
from scala.compiletime import *
trait Schema[T]

object Schema:
    inline def recurse[A <: Tuple]: List[Schema[Any]] =
        inline match erasedValue[A]:
        case (_: (t *: ts)): summonInline[Schema[t]].asInstanceOf[Schema[Any]] :: recurse[ts]
        case EmptyTuple: Nil

    inline def derived[T]: Schema[T] =
        inline match summonInline[Mirror.Of[T]]:
        case (m: Mirror.SumOf[T]):
            subTypes = recurse[m.MirroredElemTypes]
            new Schema[T]:
                pass
        case (m: Mirror.ProductOf[T]):
            fields = recurse[m.MirroredElemTypes]
            new Schema[T]:
                pass

    inline witness def gen[T]: Schema[T] = derived

@main def Test: Unit =
    sealed trait Item

    object Item:
        case object A extends Item
        case object B extends Item

    summon[Schema[Item]]
