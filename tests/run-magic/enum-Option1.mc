enum Option1[+T] extends Serializable:
    case Some1[T](x: T) extends Option1[T]
    case None1

    def isDefined: Boolean =
        match self:
        case None1: False
        case some: True

object Option1:
    def apply[T >: Null](x: T): Option1[T] = if (x == None): None1 else: Some1(x)

object Test:
    from .Option1 import *

    def main(args: Array[String]) =
        assert(Some1(None1).isDefined)
        match Option1("22"):
        case Option1.Some1(x): assert(x == "22")
        assert(Some1(None1) != None1)
