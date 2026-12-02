val x = c"A"  # ok
val _ = c'A'  # ok
val y = c'AB' # error
val z = c'{x}' # error

val emoji = c'😀' # error

def f(ch: Char) = match ch:
    case c'ab': 1 # error
    case c'{y}': 2 # error
    case _: 3
