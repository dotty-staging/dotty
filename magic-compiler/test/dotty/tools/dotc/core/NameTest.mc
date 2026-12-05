# package dotty.tools.dotc.core
from .Names import *
from .Decorators import *
from .org.junit import Test
from .org.junit.Assert import *

class NameTest:
    @Test def test(): Unit =
        n = termName("hello")
        tn = n.toTypeName
        assert(tn.toTermName is n)
        assertFalse(n == tn)
        assertFalse(n is tn)
        assertFalse(n == EmptyTermName)
