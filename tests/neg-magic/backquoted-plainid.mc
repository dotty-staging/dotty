# Positions that require a plainid reject backquoted identifiers
def `f`(x: Int) = x                     # error
def g(`x`: Int) = x                     # error
def h[`A`](x: A) = x                    # error
def k[A: Ord as `ord`](x: A) = x        # error
class `C`                               # error
object `O`                              # error
type `T` = Int                          # error
type U = List[`A` = Int]                # error
type F = (x: Int, `y`: Int) => Int      # error
type G = (`x`: Int) => Int              # error
type R = {`r`: Int with val a: Int}     # error
val l1 = (`y`: Int) => y                # error
val l2 = `z` => z                       # error
val l3 = [`A`] => (x: A) => x           # error
from scala.collection import Map as `M` # error
val c = f(`x` = 1)                      # error
def m(x: Any) = match x:
    case Some(v) as `w`: w                # error
    case C(`a` = v): v                    # error
    case (`v`: Int): v                    # error
def n() =
    try f(1)
    except Exception as `e`: 0            # error
