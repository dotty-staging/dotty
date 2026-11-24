// Arguments of capture set parameters that are not references or
// unions of references are not converted to capture sets.
import caps.*

def foo[C^] = ()

def test(x: Object^) =
  foo[Int] // error
  foo[Nothing] // error
  foo[x.type | Int] // error
