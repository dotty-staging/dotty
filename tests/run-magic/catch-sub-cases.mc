from scala.language.experimental import subCases

enum E extends Exception:
    case A(x: Any)
    case B(x: Any)
    case C
end E

from .E import *

def test(op: => Nothing): String =
    try: op
    except Throwable as _ex_ :
        match _ex_ :
        case A(x: Int) if True if match x:
            case 1: "A(1)"
            case 2: "A(2)"
        case B(x: String) if match x:
            case "a": "B(a)"
            case "b": "B(b)"
        case _: "other"
end test

@main def Test =
    def check(e: E, r: String): Unit = assert(test(raise e) == r)
    check(A(1), "A(1)")
    check(A(2), "A(2)")
    check(A(3), "other")
    check(B("b"), "B(b)")
    check(B(1), "other")
