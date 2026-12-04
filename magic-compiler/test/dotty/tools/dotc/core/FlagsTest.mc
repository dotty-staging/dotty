# package dotty.tools.dotc.core
from .Flags import *
from .org.junit import Test
from .org.junit.Assert import *

class FlagsTest:
    private val pri = Private
    private val pro = Protected
    private val pripro = pri | pro

    @Test def test(): Unit =
        assertTrue(pripro.`is`(pri))
        assertTrue(pripro.`is`(pro))
        assertFalse(pripro.`is`(Local))
        pp = pri | pro
        assertTrue(pripro.isAllOf(pp))
        assertFalse(pri.isAllOf(pp))
        assertFalse(pri.isAllOf(pripro))
        assertFalse(Method == Abstract)
