from .language.experimental import saferExceptions
class Fail extends Exception

def foo(x: Int) =
    try:
        match x:
        case 1: raise AssertionError()
        case 2: raise Fail()
        case 3: raise java.io.IOException()
        case 4: raise Exception()
        case 5: raise Throwable()
        case _: 0
    except AssertionError as ex: 1
    except Fail as ex: 2
    except java.io.IOException as ex: 3
    except Exception as ex: 4
    except Throwable as ex: 5

def bar(x: Int): Int `throws` Exception =
    match x:
    case 1: raise AssertionError()
    case 2: raise Fail()
    case 3: raise java.io.IOException()
    case 4: raise Exception()
    case _: 0

@main def Test =
    assert(foo(1) + foo(2) + foo(3) + foo(4) + foo(5) + foo(6) == 15)
    from .unsafeExceptions import canThrowAny

    x =
        try: bar(2)
        except Fail as ex: 3
    # OK

    assert(x == 3)
