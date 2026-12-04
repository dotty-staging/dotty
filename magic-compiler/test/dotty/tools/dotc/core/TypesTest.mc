# package dotty.tools.dotc.core
from .dotty.tools import DottyTest
from .dotty.tools.dotc.core.Symbols import defn
from .dotty.tools.dotc.core import TypeOps
from .org.junit import Test
from .org.junit.Assert import assertEquals

class TypesTest extends DottyTest:
    @Test def tuple3TypeSize =
        tpe = defn.TupleType(3).nn.appliedTo(List(defn.IntType, defn.BooleanType, defn.DoubleType))
        assertEquals(3, tpe.typeSize)

    @Test def tuple3ConsTypeSize =
        tpe = TypeOps.nestedPairs(List(defn.IntType, defn.BooleanType, defn.DoubleType))
        assertEquals(3, tpe.typeSize)
