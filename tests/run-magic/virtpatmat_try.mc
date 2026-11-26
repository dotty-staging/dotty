object Test extends App:
    case class A(x: String) extends Throwable

    class B extends Exception:
        override def toString = "B"

    def bla = 0
    try: raise new A("meh")  # this should emit a "catch-switch"
    except Throwable as _ex_ :
        match _ex_ :
        case (y: A): println(y.x)
        case ((_: A) | (_: B)): println("B")
        case (_: Throwable): println("other")
        case _: raise
    try: raise new B  # case classes and alternative flattening aren't supported yet, but could be in principle
    except Throwable as _ex_ :
        match _ex_ :
        # case A(x) => println(x)
        case (y: A): println(y.x)
        case ((_: A) | (_: B)) as x: println(x)
        case (_: Throwable): println("other")
        case _: raise

    def simpleTry: Unit =
        try: bla
        except Throwable as _ex_ :
            match _ex_ :
            case (x: Exception) if x.getMessage == "test": println("first case " + x)
            case (x: Exception): println("second case " + x)
            case _: raise

    def typedWildcardTry: Unit =
        try: bla
        except ClassCastException: bla

    def wildcardTry: Unit =
        try: bla
        except Throwable: bla

    def tryPlusFinally: Unit =
        try: bla
        finally: println("finally")

    def catchAndPassToLambda: Unit =
        try: bla
        except Exception as ex:
            f = () => ex
