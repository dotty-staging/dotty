// Singleton types and unions of them are converted to capture sets
// when passed as arguments to capture set parameters.
import language.experimental.namedTypeArguments
import caps.*

class IO
class L[C^]
class Pair[A, C^]

def foo[C^] = ()
def two[A, C^] = ()
def dep[C^, D^ <: {C}] = ()
def use[C^](io: IO^{C}): IO^{C} = io

class Ref:
  def self = foo[this.type]

def test(x: IO^, y: IO^) =
  // inferred types
  val l = L[x.type]()
  val l1: L[x.type] = l
  val l2: L[{x}] = l
  val p = Pair[Int, x.type | y.type]()
  val p1: Pair[Int, {x, y}] = p

  // named type arguments, in either order
  two[A = Int, C = x.type]
  two[C = x.type, A = Int]
  two[C = x.type | y.type]

  // bounds that refer to another capture set parameter
  dep[x.type | y.type, x.type]

  // capture sets of value parameters
  val x1: IO^{x} = use[x.type](x)
  val xy: IO^{x, y} = use[x.type | y.type](x)
