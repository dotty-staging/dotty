# A bare `except` catches every exception, and a bare `raise` in it rethrows it.

def f(x: Int): Int =
    try: 10 / x
    except: -1

def g(x: Int): Int =
    try:
        try: 10 / x
        except: raise
    except ArithmeticException as e: -2

@main def Test =
    assert(f(0) == -1)
    assert(f(5) == 2)
    assert(g(0) == -2)
    assert(g(5) == 2)
