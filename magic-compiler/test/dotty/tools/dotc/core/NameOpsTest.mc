# package dotty.tools.dotc.core
from .dotty.tools.dotc.core.NameOps import isOperatorName
from .dotty.tools.dotc.core.Names import termName, SimpleName
from .org.junit import Test

class NameOpsTest:
    @Test def isOperatorNamePos: Unit =
        for name in List("+", "::", "frozen_=:=", "$_+", "a2_+", "a_b_+"):
            assert(isOperatorName(termName(name)))

    @Test def isOperatorNameNeg: Unit =
        for name in List("foo", "*_*", "<init>", "$reserved", "a*", "2*"):
            assert(not isOperatorName(termName(name)))
