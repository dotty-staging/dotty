# package dotty.tools.dotc.transform
from dotty.tools.dotc.transform.MegaPhase import MiniPhase
from dotty.tools.dotc.core.Contexts import Context
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.ast.tpd import *
from dotty.tools.dotc.core import Flags
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc import report
from dotty.tools.dotc.reporting import IllegalUseOfSpecialized
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.core.NameKinds import ContextBoundParamName
from dotty.tools.dotc.core.Contexts import ctx
from dotty.tools.dotc.core.Decorators import em
from dotty.tools.dotc.inlines import Inlines
from dotty.tools.dotc.transform.Specialization import isSpecializationCandidate
from dotty.tools.dotc.transform.Specialization import isSpecializedTrait
from dotty.tools.dotc.util import SrcPos

object CheckInlineTraits:
    val name: String = "checkInlineTraits"
    val description: String = "check if inline & specialized traits are present and are correctly used"

class CheckInlineTraits extends MiniPhase:
    override def phaseName: String = CheckInlineTraits.name
    override def description: String = CheckInlineTraits.description
    override def changesMembers: Boolean = False
    override def changesParents: Boolean = False
    override def runsAfter: Set[String] = Set("typer")

    override def transformIdent(tree: Ident)(using Context): Tree =
        if not tree.name.isTypeName:
            val sym = tree.symbol
            if sym == defn.SpecializedModule and (ctx.owner `ne` defn.SpecializedModule.moduleClass):
                report.error(IllegalUseOfSpecialized(), tree.srcPos)
            if sym == defn.SpecializedModule_apply: registerSpecializationsInUnit
        tree

    private def checkInlTraitPrivateMemberIsLocal(sym: Symbol, srcPos: SrcPos)(using Context): Unit =
        if sym.exists and not sym.`is`(Synthetic) and sym.owner.isInlineTrait and sym.isAllOf(Private, butNot = Local):
            report.error(
                "\n          implementation restriction: inline traits cannot have non-local private members.\n          This also means no retained inline methods.\n          ",
                srcPos
            )

    override def transformValDef(tree: ValDef)(using Context): Tree =
        checkInlTraitPrivateMemberIsLocal(tree.symbol, tree.srcPos)
        tree

    override def transformDefDef(tree: DefDef)(using Context): Tree =
        val sym = tree.symbol
        checkInlTraitPrivateMemberIsLocal(sym, tree.srcPos)
        val isConstructorOfNonInlineType = sym.isConstructor and not sym.owner.`is`(Inline)
        val isRegularDefDef = not sym.isConstructor and not sym.`is`(Inline)
        if isConstructorOfNonInlineType or isRegularDefDef:
            tree.paramss.flatten.foreach: param =>
                if SpecializedEvidence.unapply(param.tpe.widen.dealias).nonEmpty:
                    report.error(
                        "Only inline traits and inline functions may take Specialized type parameters",
                        param.srcPos
                    )
        tree

    override def prepareForOther(tree: Tree)(using Context): Context =
        match tree:
        case (tree: AppliedTypeTree):
            val sym = tree.tpt.symbol
            if sym != defn.orType and sym != defn.andType and sym == defn.SpecializedClass and not (ctx.owner.name.`is`(ContextBoundParamName) or ctx.owner.ownersIterator.contains(defn.SpecializedModule_apply)):
                report.error(IllegalUseOfSpecialized(), tree.srcPos)
            ctx
        case _: ctx

    override def transformTypeDef(tree: TypeDef)(using Context): Tree =
        val sym = tree.symbol
        if sym.isInlineTrait: registerSpecializationsInUnit

        val containUseOfSpecialized =
            tree.rhs.tpe.existsPart(t => t.typeSymbol == defn.SpecializedClass.asType)

        if containUseOfSpecialized and (sym `ne` defn.SpecializedClass):
            report.error(IllegalUseOfSpecialized(), tree.srcPos)
        tree

    override def transformBlock(tree: Block)(using Context): Tree =
        match tree:
        case AnonymousClassInstance(anon):
            def deandify(tp: Type): Iterator[Type] =
                match tp:
                case AndType(l, r): deandify(l) ++ deandify(r)
                case _: Iterator.single(tp)

            def checkSpecializedMixins(tpe: AndType) =
                deandify(tpe) `foreach` local:
                    _ =>
                        Specialization.unapply(_, anon.typeTree.span) `foreach` local:
                            spec =>
                                if spec.hasSpecializedParams:
                                    report.error(
                                        "\n                Anonymous classes acting as instances of Specialized traits may not mix in other traits; \n                You can make a named object instead if you like.\n                ",
                                        anon.srcPos
                                    )

            match anon.typeTree.tpe:
            case (tpe: AndType):  #[ Multiple mixed in traits will be typed as an AndType ]#
                checkSpecializedMixins(tpe)
                tree
            case tpe:
                Specialization.unapply(tpe, anon.typeTree.span).foreach: spec =>
                    if spec.hasSpecializedParams:
                        # Only allowed to contain evidence parameters
                        if not anon.body.forall(x => x.symbol.name.`is`(ContextBoundParamName)):
                            report.error(
                                "\n                      Anonymous classes acting as instances of Specialized traits may not have additional members; \n                      you can make a named object instead if you like.\n                      ",
                                anon.srcPos
                            )

                        def hasOnlyValidParents: Boolean =
                            match anon.parentCalls:
                            case (obj :: parentsOfSpecTrait) :+ (Apply(_, _) as app):
                                val isFirstParentObject = obj.symbol.owner == ctx.definitions.ObjectClass

                                val validOtherParents =
                                    parentsOfSpecTrait.forall(x => spec.symbol.asClass.baseClasses.contains(x.symbol.owner))

                                isFirstParentObject and validOtherParents
                            case _: False

                        if not hasOnlyValidParents:
                            report.error(
                                "\n                      Anonymous classes acting as instances of Specialized traits may not mix in other traits; \n                      you can make a named object instead if you like.\n                      ",
                                anon.srcPos
                            )
                        registerSpecializationsInUnit
                tree
        case _: tree

    override def transformTemplate(tree: Template)(using Context): Tree =
        if tree.parents.exists(parent => Inlines.symbolFromParent(parent).isInlineTrait):
            registerSpecializationsInUnit
        tree

    private inline def registerSpecializationsInUnit(using Context): Unit =
        ctx.compilationUnit.needsInlining := True
        ctx.compilationUnit.hasSpecializations := True
