#> using options -Yexplicit-nulls
# Flow typing of null tests with Magic's `and`, `or`, `not` and `is`, and of
# assignments to local variables in `try` statements.

class E(val name: String, val next: E | Null)

def andTest(e: E | Null): Boolean = e != None and e.name == "x"
def orTest(e: E | Null): Boolean = e == None or e.name == "x"
def notTest(e: E | Null): Boolean = not (e == None) and e.name == "x"

def ifAnd(e: E | Null): String =
    if e != None and e.name == "x": e.name else: ""

def ifNotIs(e: E | Null): String =
    if not (e is None): e.name else: ""

def ifIsOr(e: E | Null): String =
    if e is None or e.name == "": "" else: e.name

def whileAnd(e0: E | Null): Int =
    var e: E | Null := e0
    var n := 0
    while e != None and e.name != "x":
        n += 1
        e := e.next
    n

def tryAssign(): Unit =
    var e: E | Null := None
    try:
        e := E("x", None)
        println(e.name)
    finally:
        if e != None: println(e.name)
