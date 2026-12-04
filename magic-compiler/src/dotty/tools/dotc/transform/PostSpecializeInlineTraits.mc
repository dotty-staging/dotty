# package dotty.tools.dotc
# package transform
from .core import *
from .Flags import *
from .Contexts import *
from .Symbols import *
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.ast.Trees import *
from .dotty.tools.dotc.core.Phases import Phase
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc import CompilationUnit
from .dotty.tools.dotc.config.Feature import inlineTraitsEnabledSomewhere

open class PostSpecializeInlineTraits extends Phase:
    from .tpd import *
    override open def phaseName: String = PostSpecializeInlineTraits.name
    override open def description: String = PostSpecializeInlineTraits.description
    override open def isEnabled(using Context): Boolean = inlineTraitsEnabledSomewhere

    override #[protected]# open def run(using Context): Unit =
        unit = ctx.compilationUnit
        if unit.hasSpecializations:
            inlinedMembers =
                ctx.inlineTraitState.inlineOrigins.flatMap:
                    case (inlined, origins):
                        origins.collect:
                            case original if not inlined.isType and inlined.name == original.name:
                                ((inlined.owner, original), inlined)
                .toMap

            def adaptInlinedMembers(tree: Tree): Tree =
                new TreeMap:
                    override def transform(tree: Tree)(using Context): Tree =
                        match tree:
                        case (select: Select) if not select.qualifier.isInstanceOf[Super] and not select.symbol.isType:
                            qualifier = transform(select.qualifier)
                            match qualifier.tpe.widen.baseClasses.flatMap(owner => inlinedMembers.get((owner, select.symbol))).headOption:
                            case Some(sym): qualifier.selectWithSig(sym).withSpan(select.span).withAttachmentsFrom(select)
                            case `None`: cpy.Select(select)(qualifier, select.name)
                        case _: super.transform(tree)
                .transform(tree)

            if inlinedMembers.nonEmpty: unit.tpdTree := adaptInlinedMembers(unit.tpdTree)

object PostSpecializeInlineTraits:
    val name: String = "postSpecializeInlineTraits"
    val description: String = "Fixup code after inline trait specialization"
