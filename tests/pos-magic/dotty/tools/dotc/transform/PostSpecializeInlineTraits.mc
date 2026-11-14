# package dotty.tools.dotc
# package transform
from core import *
from Flags import *
from Contexts import *
from Symbols import *
import dotty.tools.dotc.ast.tpd
from dotty.tools.dotc.ast.Trees import *
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.config.Feature.inlineTraitsEnabledSomewhere

class PostSpecializeInlineTraits extends Phase:
    from tpd import *
    override def phaseName: String = PostSpecializeInlineTraits.name
    override def description: String = PostSpecializeInlineTraits.description
    override def isEnabled(using Context): Boolean = inlineTraitsEnabledSomewhere

    override #[protected]# def run(using Context): Unit =
        val unit = ctx.compilationUnit
        if unit.hasSpecializations:
            val inlinedMembers =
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
                            val qualifier = transform(select.qualifier)
                            match qualifier.tpe.widen.baseClasses.flatMap(owner => inlinedMembers.get((owner, select.symbol))).headOption:
                            case Some(sym): qualifier.selectWithSig(sym).withSpan(select.span).withAttachmentsFrom(select)
                            case `None`: cpy.Select(select)(qualifier, select.name)
                        case _: super.transform(tree)
                .transform(tree)

            if inlinedMembers.nonEmpty: unit.tpdTree := adaptInlinedMembers(unit.tpdTree)

object PostSpecializeInlineTraits:
    val name: String = "postSpecializeInlineTraits"
    val description: String = "Fixup code after inline trait specialization"
