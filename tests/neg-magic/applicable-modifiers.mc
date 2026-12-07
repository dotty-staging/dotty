#[ A modifier that does not apply to the kind of definition it precedes is
 * rejected by the parser, and then dropped so that the definition itself is
 * still checked. Magic names the modifier as it is written: `witness`, `update`
 * and `consume` rather than the flags they stand for.
]#

object Values:
    opaque val a = 1  # error
    sealed val b = 1  # error
    transparent val c = 1  # error

object Variables:
    opaque var a := 1  # error
    transparent var b := 2  # error
    abstract var c := 3  # error

object Methods:
    lazy def f = 1  # error
    erased def g = 1  # error
    opaque def h = 1  # error

witness class C  # error
update class D  # error
consume class E  # error
lazy class F  # error

inline type T = Int  # error
sealed type U = Int  # error
update type V = Int  # error
witness type W = Int  # error
consume type X = Int  # error

lazy object O  # error
inline object P  # error
abstract object Q  # error
transparent object R  # error
