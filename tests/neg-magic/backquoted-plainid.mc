#> using options -Ystop-after:parser

# Positions that require a plainid reject backquoted identifiers
def `f`(x: Int) = x                     # ok
def g(`x`: Int) = x                     # ok
def h[`A`](x: A) = x                    # ok
def k[A: Ord as `ord`](x: A) = x        # ok
class `C`                               # ok
object `O`                              # ok
type `T` = Int                          # ok
type U = List[`A` = Int]                # ok
type F = (x: Int, `y`: Int) => Int      # ok
type G = (`x`: Int) => Int              # ok
type R = {`r`: Int with val a: Int}     # ok
val l1 = (`y`: Int) => y                # ok
val l2 = `z` => z                       # ok
val l3 = [`A`] => (x: A) => x           # ok
from scala.collection import Map as `M` # ok
val c = f(`x` = 1)                      # ok
def m(x: Any) = match x:
    case Some(v) as `w`: w                # ok
    case C(`a` = v): v                    # ok
    case (`v`: Int): v                    # error
def n() =
    try: f(1)
    except Exception as `e`: 0            # ok
