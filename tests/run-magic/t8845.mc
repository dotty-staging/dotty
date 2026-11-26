# crashes compiler under GenASM, works under GenBCode.
object Interpreter:
    def mkDataProp(i: Int) = i

    def `break`(n: Int): Unit =
        try:
            match n:
            case _:
                newDesc = mkDataProp(n)
                match n:
                case _: return
        except Throwable as e: ()
        finally: ()

object Test extends App:
    Interpreter.`break`(0)
