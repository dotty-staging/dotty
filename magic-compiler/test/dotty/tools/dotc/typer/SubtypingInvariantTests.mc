# package dotty.tools.dotc.typer
from .dotty.tools import DottyTest
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.Types import TypeBounds
from .dotty.tools.dotc.typer.ProtoTypes import newTypeVar
from .org.junit import Test

class SubtypingInvariantTests extends DottyTest:
    @Test def typeVarInvariant(): Unit =
        checkCompile("typer", "class A"): (_, ctx0) =>
            witness val given_Context: Context = ctx0
            a = newTypeVar(TypeBounds.empty)
            b = newTypeVar(TypeBounds.empty)
            assert(a <:< b)
            assert(a `frozen_<:<` b)
