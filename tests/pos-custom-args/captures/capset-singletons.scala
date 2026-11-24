/** An example */
import language.experimental.captureChecking
import caps.*

class L[C^]
def foo[C^] = ()
def bar[X] = ()

def test(x: Object^, y: Object^) =
    foo[x.type]
    foo[x.type | y.type]
    bar[L[x.type]]



