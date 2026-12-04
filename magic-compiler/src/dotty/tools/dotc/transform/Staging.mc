# package dotty.tools.dotc
# package transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Phases import *
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.inlines import Inlines
from .dotty.tools.dotc.util import SrcPos
from .dotty.tools.dotc.staging.StagingLevel import *
from .dotty.tools.dotc.staging import CrossStageSafety
from .dotty.tools.dotc.staging import HealType

open class Staging extends MacroTransform:
    """ Checks that staging level consistency holds and heals types used in higher levels.

        See `CrossStageSafety`
    """
    from .tpd import *
    override open def phaseName: String = Staging.name
    override open def description: String = Staging.description
    override open def runsAfter: Set[String] = Set(Inlining.name)
    override open def allowsImplicitSearch: Boolean = True

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        if (ctx.phase <= stagingPhase):
            # Recheck that staging level consistency holds but do not heal any inconsistent types as they should already have been heald
            match tree:
            case PackageDef(pid, _) if tree.symbol.owner == defn.RootClass:
                checker =
                    new CrossStageSafety:
                        override #[protected]# def healType(pos: SrcPos)(tpe: Type)(using Context) =
                            new HealType(pos):
                                override #[protected]# def tryHeal(tp: TypeRef): TypeRef =
                                    sym = tp.symbol
                                    def symStr = if (sym.`is`(ModuleClass)): sym.sourceModule.show else: i"{sym.name}.this"
                                    errMsg = s"\nin {ctx.owner.fullName}"
                                    assert(
                                        ctx.owner.hasAnnotation(defn.QuotedRuntime_SplicedTypeAnnot) or (sym.isType and levelOf(sym) > 0),
                                        em"access to {symStr} from wrong staging level:\n                      | - the definition is at level {levelOf(sym)},\n                      | - but the access is at level {level}.{errMsg}"
                                    )
                                    tp
                            .apply(tpe)

                checker.transform(tree)
            case _: ()
        if not Inlines.inInlineMethod:
            match tree:
            case (tree: RefTree):
                assert(
                    level != 0 or tree.symbol != defn.QuotedTypeModule_of,
                    "scala.quoted.Type.of at level 0 should have been replaced with Quote AST in staging phase"
                )
            case _: ()
            match tree.tpe:
            case TypeRef(prefix, _) as tpe if tpe.typeSymbol.isTypeSplice:
                # Type splices must have a know term ref, usually to an implicit argument
                # This is mostly intended to catch `quoted.Type[T]#splice` types which should just be `T`
                assert(prefix.isInstanceOf[TermRef] or prefix.isInstanceOf[ThisType], prefix)
            case _: ()
            # OK
    end checkPostCondition

    override #[protected]# open def run(using Context): Unit =
        if (ctx.compilationUnit.needsStaging): super.run

    #[protected]# open def newTransformer(using Context): Transformer =
        new Transformer:
            override def transform(tree: tpd.Tree)(using Context): tpd.Tree =
                (new CrossStageSafety).transform(tree)

object Staging:
    val name: String = "staging"
    val description: String = "check staging levels and heal staged types"
