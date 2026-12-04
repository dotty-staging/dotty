# package dotty.tools.dotc
# package transform
from .core import *
from .MegaPhase import MiniPhase
from .Contexts import *
from .Types import *
from .Symbols import *
from .SymDenotations import *
from .Flags import *
from .ast import *
from .Decorators import *
from .StdNames import *

object CheckLoopingImplicits:
    val name: String = "checkLoopingImplicits"
    val description: String = "check that implicit defs do not call themselves in an infinite loop"

open class CheckLoopingImplicits extends MiniPhase:
    """ Checks that some definitions do not call themselves in an infinite loop
        This is an incomplete check, designed to catch some likely bugs instead
        of being exhaustive. The situations where infinite loops are diagnosed are
         1. A given method should not directly call itself
         2. An apply method in a given object should not directly call itself
         3. A lazy val should not directly force itself
         4. An extension method should not directly call itself

        In all these cases, there are some situations which would not lead to
        an infinite loop at runtime. For instance, the call could go at runtime to an
        overriding version of the method or val which breaks the loop. That's why
        this phase only issues warnings, not errors, and also why we restrict
        checks to the 4 cases above, where a recursion is somewhat hidden.
        There are also other more complicated calling patterns that could also
        be diagnosed as loops with more effort. This could be improved in the future.
    """
    private val thisPhase: {self} = self
    from .tpd import *
    override open def phaseName: String = CheckLoopingImplicits.name
    override open def description: String = CheckLoopingImplicits.description
    override open def transformValDef(mdef: ValDef)(using Context): Tree = transform(mdef)
    override open def transformDefDef(mdef: DefDef)(using Context): Tree = transform(mdef)

    open def transform(mdef: ValOrDefDef)(using Context): Tree =
        sym = mdef.symbol

        def checkNotSelfRef(t: RefTree) =
            if t.symbol `eq` sym:
                report.warning(em"Infinite loop in function body\n                  |{mdef.rhs}", mdef.rhs.srcPos)

        def checkNotLooping(t: Tree): Unit =
            match t:
            case t if InstrumentCoverage.isCoverageProbe(t): ()
            case (t: Ident): checkNotSelfRef(t)
            case Select(qual, _) as t:
                checkNotSelfRef(t)
                checkNotLooping(qual)
            case Apply(fn, args):
                checkNotLooping(fn)
                match fn.tpe.widen:
                # Boolean && and || aren't defined with by-name parameters
                # and therefore their type isn't an ExprType, so we exempt them by symbol name
                case (mt: MethodType) if t.symbol != defn.Boolean_&& and t.symbol != defn.Boolean_|| :
                    args.lazyZip(mt.paramInfos).foreach: (arg, pinfo) =>
                        if not pinfo.isInstanceOf[ExprType]: checkNotLooping(arg)
                case _: ()
            case TypeApply(fn, _): checkNotLooping(fn)
            case Block(stats, expr):
                stats.foreach(checkNotLooping)
                checkNotLooping(expr)
            case Inlined(_, bindings, expr):
                bindings.foreach(checkNotLooping)
                checkNotLooping(expr)
            case Typed(expr, _): checkNotLooping(expr)
            case Assign(lhs, rhs):
                checkNotLooping(lhs)
                checkNotLooping(rhs)
            case If(cond, _, _): checkNotLooping(cond)
            case Match(selector, _): checkNotLooping(selector)
            case Labeled(_, expr): checkNotLooping(expr)
            case Return(expr, _): checkNotLooping(expr)
            case WhileDo(cond, _): checkNotLooping(cond)
            case Try(block, _, finalizer):
                checkNotLooping(block)
                checkNotLooping(finalizer)
            case SeqLiteral(elems, _): elems.foreach(checkNotLooping)
            case (t: ValDef) if not t.symbol.`is`(Lazy): checkNotLooping(t.rhs)
            case _: ()

        if sym.isOneOf(GivenOrImplicit | Lazy | ExtensionMethod) or sym.name == nme.apply and sym.owner.`is`(Module) and sym.owner.sourceModule.isOneOf(GivenOrImplicit):
            checkNotLooping(InstrumentCoverage.stripLeadingCoverage(mdef.rhs))
        mdef
    end transform
end CheckLoopingImplicits
