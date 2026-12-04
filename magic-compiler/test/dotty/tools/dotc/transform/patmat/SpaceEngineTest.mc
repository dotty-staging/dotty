# package dotty.tools
# package dotc
# package transform
# package patmat
from .Space import Empty, Prod, Typ
from .compilerSupport import inCompilerContext
from .core import *
from .Annotations import *
from .Contexts import *
from .Decorators import *
from .Flags import *
from .Names import *
from .StdNames import *
from .Symbols import *
from .Types import *
from .ast import *
from .tpd import *
from .vulpix import TestConfiguration
from .TestConfiguration import basicClasspath
from .org import junit
from .junit import Test
from .junit.Assert import *

class SpaceEngineTest:
    from .SpaceEngine import *

    @Test def isSubspaceTest1: Unit =
        inCompilerContext(basicClasspath):
            # Testing the property of `isSubspace` that:
            # isSubspace(a, b)  <=>  simplify(simplify(a) - simplify(a)) == Empty
            # Previously there were no simplify calls,
            # and this is a counter-example,
            # for which you need either to simplify(b) or simplify the minus result.

            tp = defn.ConsType.appliedTo(defn.AnyType)
            unappTp = requiredMethod("scala.collection.immutable.::.unapply").termRef
            params = List(Empty, Typ(tp))
            a = Prod(tp, unappTp, params)
            b = Empty
            res1 = a.isSubspace(b)
            a2 = a.simplify
            b2 = b.simplify
            rem1 = minus(a2, b2)
            rem2 = rem1.simplify
            res2 = rem2 == Empty
            assertEquals(
                i"|isSubspace:\n          |\n          |isSubspace(a, b) = {res1}\n          |\n          |Should be equivalent to:\n          |simplify(simplify(a) - simplify(b)) == Empty\n          |simplify(a2          - b2)          == Empty\n          |simplify(rem1)                      == Empty\n          |rem2                                == Empty\n          |\n          |a    = {a}\n          |b    = {b}\n          |a2   = {a2}\n          |b2   = {b2}\n          |rem1 = {rem1}\n          |rem2 = {rem2}\n          |\n          |".stripMargin,
                res1,
                res2
            )
