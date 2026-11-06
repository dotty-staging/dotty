# Single-line suites at the end of a file without a final newline

def f(a: Boolean, g: () -> Int): Int =
    if a: g() else: 0

def h(a: Boolean) =
    if a: println("yes")