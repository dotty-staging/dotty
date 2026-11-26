def foo(x: Int): Int =
    if x == 1:
        return:
            y = 2
            x + y
    else: 2

def bar(): Unit =
    return
    assert(False)

@main def Test =
    assert(foo(1) == 3)
    bar()
