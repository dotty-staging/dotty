from scala.language.experimental import subCases

enum E:
    case A(e: E)
    case B(e: E)
    case C

    def f: Option[E] =
        match self:
        case A(e): Some(e)
        case B(e): Some(e)
        case C: `None`
end E

from .E import *

@main def Test =
    def test(e: E): Int =
        match e:
        case A(B(e1)) if True if match e1.f:
            case Some(x) if match x:
                case A(_): 11
                case C: 12
        case B(A(e1)) if match e1.f:
            case Some(C) if False or True: 21
            case `None`: 22
        case _: 3
    end test

    def check(e: E, r: Int): Unit = assert(test(e) == r)
    check(A(A(C)), 3)
    x1 = B(A(C))
    check(A(B(x1)), 11)
    x2 = B(C)
    check(A(B(x2)), 12)
    check(A(B(C)), 3)
    check(A(B(B(B(C)))), 3)
    check(B(A(x2)), 21)
    check(B(A(C)), 22)
    check(A(A(C)), 3)
