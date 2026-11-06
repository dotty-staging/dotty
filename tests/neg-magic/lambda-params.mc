val a = (x: => Int) # error
val b = (_: => Int) => 1 # error
val c = [`A` <: Int] => (x: A) => x # error
val d = (`x`: => Int) => 1 # error
val e = 2j # error

def f(xs: Any) = match xs:
    case [a, rest*]: rest # error
    case _: Nil
