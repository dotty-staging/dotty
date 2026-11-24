// Singleton types and unions of them are converted to capture sets
// when passed as arguments to capture set parameters.
// Errors found by capture checking.
import caps.*

class IO
class L[C^]

def use[C^](io: IO^{C}): IO^{C} = io

def test(x: IO^, y: IO^) =
  val a: IO^{x} = use[x.type](y) // error
  val b: IO^{x} = use[x.type | y.type](x) // error
  val l: L[{x}] = L[x.type]()
  val m: L[{x, y}] = l // error
