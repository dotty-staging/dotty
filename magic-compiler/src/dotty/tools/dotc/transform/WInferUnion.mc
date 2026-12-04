# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.ast.tpd import InferredTypeTree
from .dotty.tools.dotc.core.Contexts import Context, ctx
from .dotty.tools.dotc.core.Decorators import em
from .dotty.tools.dotc.core.Types import OrType
from .dotty.tools.dotc import report
from .dotty.tools.dotc.reporting import ErrorMessageID
from .dotty.tools.dotc.reporting.messages import InferUnionWarning
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase

open class WInferUnion extends MiniPhase:
    override open def phaseName: String = WInferUnion.name
    override open def description: String = WInferUnion.description
    override open def isEnabled(using Context): Boolean = ctx.settings.Whas.inferUnion

    override open def transformTypeApply(tree: tpd.TypeApply)(using Context): tpd.Tree =
        inferredOrTypes =
            tree.args.find: tpt =>
                tpt.isInstanceOf[InferredTypeTree] and tpt.tpe.stripTypeVar.matchWith:
                    case (tp: OrType) if tp.isSoft: True
                    case _: False

        inferredOrTypes.foreach(tpt => report.warning(InferUnionWarning(tpt.tpe.stripTypeVar), tpt.srcPos))
        tree

object WInferUnion:
    val name = "Winfer-union"
    val description = "check for type arguments inferred as union types"
