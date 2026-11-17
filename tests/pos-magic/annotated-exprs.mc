# Expressions with several annotations
def f(x: Int) =
    g(x: @unchecked)
    g(x: @unchecked @deprecated("old"))
    (x: @a @b @c)
