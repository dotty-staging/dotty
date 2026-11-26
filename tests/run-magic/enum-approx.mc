enum Fun[-T, +U >: Null]:
    def f: T => U =
        match self:
        case Identity(g): g
        case ConstNull: (_ => None)
        case ConstNullClass(): (_ => None)
        case ConstNullSimple: None

    case Identity[T, U >: Null](g: T => U) extends Fun[T, U]
    case ConstNull
    case ConstNullClass()
    case ConstNullSimple

object Test:
    def main(args: Array[String]) =
        val x: Null = Fun.ConstNull.f("abc")
        val y: Null = Fun.ConstNullClass().f("abc")
        assert(Fun.ConstNullSimple.f == None)
