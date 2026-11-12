val z: (?, ?) = (1, 2) # ok

???.isInstanceOf[? *: ?] # ok

def foo(f: (?) => Boolean) = ??? # error

val e: ? = 1               # error
val g: Int => ? = ???      # error