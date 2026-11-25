#> using options -Ystop-after:parser

# Consecutive `from` imports
from a.b import c
from .d import *

# `not` at the start of a line
def isNotEmpty: Boolean =
    """Doc"""
    not elems.isEmpty

# Typed pattern variables in parentheses
def f(x: Any) =
    match x:
    case (c: Const): c
    case (_: Var): 1
    case _: 2

# Single-line suites followed by more lines
def g(x: Int) =
    if x > 0: a
    else: b

# Case guards ending in an expression followed by `:`
def h(x: Any) =
    match x:
    case (tm: Map) if self.isInstanceOf[HiddenSet]:
        self
    case _: x

# String interpolation, with escaped newlines not treated as dedented strings
val s = i"x {y} z"
val t = i"\nNote that {sym} is a capability"
val u = mkString("\nbecause ", "\nand ", "")

# Case classes
case class C(x: Int)

# Optional types
class D(override val owner: Symbol):
    private var myRepr: Name? := None
    def f(x: Name?, y: List[Int?]): Name? | String
    def g(): Name?
    def h = 1

# Local witnesses
def k() =
    witness val vs = VarState()
    vs

# Witness patterns
def w(x: Any) =
    match x:
    case (witness c: Ctx): c
    case (witness _: Ctx): 1
    case _: 2

# Bare raise and raise with a suite
def r() =
    raise
def r2() =
    raise:
        e
# Unit type
type Unit0 = ()
type Thunk = () => Int
# Alternative patterns are not infix operations
def alts(x: Any) = match x:
    case 1 | 2: 0
    case a :: b | Nil: 1
    case _: 2
# break, continue, bare raise and `_` end a statement
def ends() =
    while true:
        break
        continue
    raise
    1
from a.b import c as _
class AfterImport
@deprecated("x") def annotated() = 1
# `new` without a body creates no anonymous class
def news() =
    val a = new C
    val b = new C[Int](1)(2)
    val c = new C:
        def f = 1
# A check statement `if c` ends at the line end; conditions can continue on indented lines
def checks(c: Boolean) =
    if c
    g(1)
    if c else: raise
    h(2)
    if a and
        b:
        1
    if a
        and b:
        2
    if a
        or b
        or c:
        3
    match x:
    case y if a
        and b: 4
    case _: 5

# guards followed by sub-matches
def sub(x: Any, y: Int) = match x:
    case Some(z) if z == 1 if match y:
        case 2: 3
    case Some(z) if match y:
        case 3: 4
    case Some(z) if z == 2:
        5
    case _: 0

# prefix splice patterns
def splice(xs: Any) = match xs:
    case [a, *rest]: rest
    case [*init, b]: init
    case Seq(a, *rest): rest
    case _: Nil

# floating point literals
val fp1 = 1.5
val fp2 = .5
val fp3 = 1e5
val fp4 = 1.5e-3

# local type definitions, abstract extension methods in traits
def localType =
    type T = Int
    type U
    1
trait Ext:
    extension (x: Int):
        def twice: Int

# empty and path capture sets
def caps(x: Int^{}, y: Int^{a.b.c}) = x

# operators start with an operator character
val ops = a +: b :: c

# Capability filters are not swallowed as selections
def capFilters(x: String^{a.b.only[A.B], a.exclude[D].exclude[E].rd, c.rd}): Unit = ()

# A string literal at the end of a block is its result, not a docstring
def lastString(): String =
    def g = 1
    "result"

# Alternatives in parentheses can start with a literal
def litAlts(x: Option[Int]) =
    match x:
    case Some(1 | 2): 1
    case Some(-3 | 4): 2
    case Some(5: Int): 3
    case _: 0

# Placeholders after prefix operators and spreads
def placeholders(xs: List[Int]) =
    xs.map(-_)

# using clauses with val, var and override parameters
class UsingVal(using val x: Int)
class UsingOverride(using override val y: Int) extends UsingVal(using y)

# Comparison operators in infix types and patterns
type Cmp = A < B
def cmpPat(x: Any) =
    match x:
    case a < b: 1
    case _: 0

# with statements
def withStats(name: String) =
    with open(name) as f:
        f.read()
    with lock: count += 1
    with open(name) as f: f.read()
