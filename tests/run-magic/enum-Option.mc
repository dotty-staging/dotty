enum Option[+T] extends Serializable:
    case Some[T](x: T) extends Option[T]
    case `None`

    def isDefined: Boolean =
        match self:
        case `None`: False
        case some: True

object Option:
    def apply[T >: Null](x: T): Option[T] = if (x == None): `None` else: Some(x)

object Test:
    from .Option import *

    def main(args: Array[String]) =
        assert(Some(`None`).isDefined)
        match Option("22"):
        case Option.Some(x): assert(x == "22")
        assert(Some(`None`) != `None`)
