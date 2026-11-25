# Identifiers named like soft modifiers, used as expressions
val x = 1
val open = (y: Int) => y
val lazy = 0
def update(y: Int) = y

def f() =
    open
    update(x)
def g() =
    lazy
    open(x)
class C:
    transparent inline def h() = 1
# Soft modifiers spread over several lines still start a definition
class D:
    transparent
    inline
    def h() = 1
    private
    open
    class E
