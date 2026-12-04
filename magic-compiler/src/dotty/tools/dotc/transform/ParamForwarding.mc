# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Types import *
from .Symbols import *
from .Flags import *
from .DenotTransformers import *
from .StdNames import *
from .Decorators import *
from .MegaPhase import *
from .NameKinds import ParamAccessorName

open class ParamForwarding extends MiniPhase, IdentityDenotTransformer:
    """ For all private parameter accessors

            private val x: T = ...

        If there is a chain of parameter accessors starting with `x` such that
        (1) The last parameter accessor in the chain is a field that's accessible
            from the current class, and
        (2) each preceding parameter is forwarded in the supercall of its class
            to a parameter that's also named `x`
        then change the accessor to

        ```
            private def x$accessor: T = super.x'.asInstanceOf[T]
        ```

        where x' is a reference to the final parameter in the chain.
        Property (1) is established by the @see forwardParamAccessors method in PostTyper.

        The reason for renaming `x` to `x$accessor` is that private methods in the JVM
        cannot override public ones.

        The aim of this transformation is to avoid redundant parameter accessor fields.
    """
    from .ast.tpd import *
    from .ParamForwarding import inheritedAccessor
    private def thisPhase: ParamForwarding = self
    override open def phaseName: String = ParamForwarding.name
    override open def description: String = ParamForwarding.description

    open def transformIfParamAlias(mdef: ValOrDefDef)(using Context): Tree =
        sym = mdef.symbol.asTerm
        if sym.`is`(SuperParamAlias):
            assert(sym.`is`(ParamAccessor, butNot = Mutable))
            alias = atPhase(thisPhase)(inheritedAccessor(sym))
            if alias.exists:
                sym.copySymDenotation(name = ParamAccessorName(sym.name), initFlags = sym.flags | StableMethod, info = sym.info.ensureMethodic).installAfter:
                    thisPhase

                superAcc =
                    Super(This(currentClass), tpnme.EMPTY).withSpan(mdef.span).select(alias).ensureApplied.ensureConforms:
                        sym.info.finalResultType

                report.log(i"adding param forwarder {superAcc}")
                DefDef(sym, superAcc)
            else: mdef
        else: mdef
    end transformIfParamAlias

    override open def transformValDef(mdef: ValDef)(using Context): Tree = transformIfParamAlias(mdef)
    override open def transformDefDef(mdef: DefDef)(using Context): Tree = transformIfParamAlias(mdef)

object ParamForwarding:
    val name: String = "paramForwarding"
    val description: String = "add forwarders for aliases of superclass parameters"

    def inheritedAccessor(sym: Symbol)(using Context): Symbol =
        candidate =
            sym.owner.asClass.superClass.info.decl(sym.name).suchThat(_.`is`(ParamAccessor, butNot = Mutable)).symbol

        if not candidate.`is`(Private) and candidate.isAccessibleFrom(currentClass.thisType, superAccess = True):  # candidate might be private and accessible if it is in an outer class
            candidate
        else if candidate.`is`(SuperParamAlias): inheritedAccessor(candidate)
        else: NoSymbol
end ParamForwarding
