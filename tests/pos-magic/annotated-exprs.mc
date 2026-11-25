# Expressions with several annotations
from scala.annotation import StaticAnnotation

class a extends StaticAnnotation
class b extends StaticAnnotation
class c extends StaticAnnotation

def g(x: Int) = x

def f(x: Int) =
    g(x: @unchecked)
    g(x: @unchecked @deprecated("old"))
    (x: @a @b @c)
