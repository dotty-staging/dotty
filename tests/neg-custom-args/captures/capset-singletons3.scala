// Too many type arguments are reported even if some are converted to capture sets.
import caps.*

def foo[C^] = ()

def test(x: Object^) =
  foo[x.type, Int] // error
