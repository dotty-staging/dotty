# package dotty.tools.dotc
# package transform
from .core import *
from .dotty.tools.dotc.transform.MegaPhase import *
from .Flags import *
from .Contexts import *
from .Symbols import *
from .dotty.tools.dotc.ast import tpd
from .reporting import *
from .reporting.messages import LazyStaticField, MemberWithSameNameAsStatic, MissingCompanionForStatic, StaticFieldsOnlyAllowedInObjects, StaticFieldsShouldPrecedeNonStatic, StaticOverridingNonStaticMembers, TraitCompanionWithMutableStatic

open class CheckStatic extends MiniPhase:
    " A transformer that check that requirements of Static fields\\methods are implemented:\n 1. Only objects can have members annotated with `@static`\n 2. The fields annotated with `@static` should precede any non-`@static` fields.\n    This ensures that we do not introduce surprises for users in initialization order.\n 3. If a member `foo` of an `object C` is annotated with `@static`,\n    the companion class `C` is not allowed to define term members with name `foo`.\n 4. If a member `foo` of an `object C` is annotated with `@static`, the companion class `C`\n    is not allowed to inherit classes that define a term member with name `foo`.\n 5. Only `@static` methods and vals are supported in companions of traits.\n    Java8 supports those, but not vars, and JavaScript does not have interfaces at all.\n 6. `@static` Lazy vals are currently unsupported."
    from .ast.tpd import *
    override open def phaseName: String = CheckStatic.name
    override open def description: String = CheckStatic.description
    override open def runsAfter: Set[String] = Set(UncacheGivenAliases.name)

    # UncachedGivenAliases eliminates static lazy vals, which are flagged as errors here

    override open def transformTemplate(tree: tpd.Template)(using Context): tpd.Tree =
        defns =
            tree.body.collect:
                case (t: ValOrDefDef): t

        var hadNonStaticField := False
        for defn in defns:
            if (defn.symbol.isScalaStatic):
                if (not ctx.owner.isStaticOwner):
                    report.error(StaticFieldsOnlyAllowedInObjects(defn.symbol), defn.srcPos)
                    defn.symbol.resetFlag(JavaStatic)
                if (defn.isInstanceOf[ValDef] and hadNonStaticField):
                    report.error(StaticFieldsShouldPrecedeNonStatic(defn.symbol, defns), defn.srcPos)
                companion = ctx.owner.companionClass
                def clashes = companion.asClass.membersNamed(defn.name)
                if (not companion.exists): report.error(MissingCompanionForStatic(defn.symbol), defn.srcPos)
                else if (clashes.exists): report.error(MemberWithSameNameAsStatic(), defn.srcPos)
                else if (defn.symbol.isMutableVarOrAccessor and companion.`is`(Flags.Trait)):
                    report.error(TraitCompanionWithMutableStatic(), defn.srcPos)
                else if (defn.symbol.`is`(Flags.Lazy)): report.error(LazyStaticField(), defn.srcPos)
                else if (defn.symbol.allOverriddenSymbols.nonEmpty):
                    report.error(StaticOverridingNonStaticMembers(), defn.srcPos)
            else: hadNonStaticField := hadNonStaticField or defn.isInstanceOf[ValDef]
        tree

object CheckStatic:
    val name: String = "checkStatic"
    val description: String = "check restrictions that apply to @static members"
