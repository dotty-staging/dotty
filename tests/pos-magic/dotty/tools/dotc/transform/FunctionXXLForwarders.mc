# package dotty.tools.dotc
# package transform
from .core import *
from .Constants import Constant
from .Contexts import *
from .Flags import *
from .Definitions import *
from .DenotTransformers import *
from .StdNames import *
from .Symbols import *
from .MegaPhase import *
from .Types import *

open class FunctionXXLForwarders extends MiniPhase, IdentityDenotTransformer:
    """ This phase adds forwarder for XXL functions `apply` methods that are implemented with a method
        with explicit parameters (not in Array[Object]).

        In particular for every method
          `def apply(x1: T1, ... xn: Tn): R` in class `M` subtype of `FunctionN[T1, ..., Tn, R]` with `N` > 22
        a forwarder
          `def apply(xs: Array[Object]): R = this.apply(xs(0).asInstanceOf[T1], ..., xs(n-1).asInstanceOf[Tn]).asInstanceOf[R]`
        is generated.
    """
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = FunctionXXLForwarders.name
    override open def description: String = FunctionXXLForwarders.description

    override open def transformTemplate(impl: Template)(using Context): Template =
        def forwarderRhs(receiver: Tree, xsTree: Tree): Tree =
            argsApply = ref(xsTree.symbol).select(nme.apply)
            var idx := -1

            argss =
                receiver.tpe.widenDealias.paramInfoss.map: _ =>
                    _.map: param =>
                        idx += 1
                        argsApply.appliedToTermArgs(List(Literal(Constant(idx)))).cast(param)

            ref(receiver.symbol).appliedToArgss(argss).cast(defn.ObjectType)

        if impl.symbol.owner.`is`(Trait): return impl

        forwarders =
            impl.body.traverse:
                case (ddef: DefDef):
                    if ddef.name == nme.apply and ddef.symbol.`is`(Method) and ddef.symbol.signature.paramsSig.size > MaxImplementedFunctionArity and ddef.symbol.allOverriddenSymbols.exists(sym => defn.isXXLFunctionClass(sym.owner)):
                        yield:
                            xsType = defn.ArrayType.appliedTo(List(defn.ObjectType))
                            methType = MethodType(List(nme.args))(_ => List(xsType), _ => defn.ObjectType)
                            meth = newSymbol(ddef.symbol.owner, nme.apply, Synthetic | Method, methType)
                            DefDef(meth, paramss => forwarderRhs(ddef, paramss.head.head))
                case _: ()

        cpy.Template(impl)(body = forwarders ::: impl.body)

object FunctionXXLForwarders:
    val name: String = "functionXXLForwarders"
    val description: String = "add forwarders for FunctionXXL apply methods"
