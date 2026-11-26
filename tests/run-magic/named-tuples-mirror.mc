from scala.deriving import *
from scala.compiletime import *

type ToString[T] = match T:
    case Int: {"Int"}
    case String: {"String"}

inline def showLabelsAndTypes[Types <: Tuple, Labels <: Tuple]: List[String] =
    inline match erasedValue[Types]:
    case (_: (tpe *: types)):
        inline match erasedValue[Labels]:
        case (_: (label *: labels)):
            labelStr = constValue[label]
            tpeStr = constValue[ToString[tpe]]
            s"{labelStr}: {tpeStr}" :: showLabelsAndTypes[types, labels]
    case (_: EmptyTuple): Nil

@main def Test =
    mirror = summon[Mirror.Of[(foo: Int, bla: String)]]
    println(constValue[mirror.MirroredLabel])
    println(showLabelsAndTypes[mirror.MirroredElemTypes, mirror.MirroredElemLabels])
    namedTuple = summon[Mirror.Of[(foo: Int, bla: String)]].fromProduct((15, "test"))
    println(namedTuple.foo)
    println(namedTuple.bla)
