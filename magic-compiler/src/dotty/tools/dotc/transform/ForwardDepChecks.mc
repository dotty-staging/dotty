# package dotty.tools
# package dotc
# package transform
from .core import *
from .Symbols import *
from .Types import *
from .Contexts import *
from .Flags import *
from .Decorators import *
from .reporting import *
from .reporting.messages import ForwardReferenceExtendsOverDefinition
from .util.Spans import Span
from .util import Store
from .collection import immutable
from .ast import tpd
from .MegaPhase import MiniPhase
from scala.compiletime import uninitialized

object ForwardDepChecks:
    from .tpd import *
    val name: String = "forwardDepChecks"
    val description: String = "ensure no forward references to local vals"
    type LevelAndIndex = immutable.Map[Symbol, (LevelInfo, Int)]

    open class OptLevelInfo:
        open def levelAndIndex: LevelAndIndex = Map.empty
        open def enterReference(sym: Symbol, span: Span): Unit = ()

    open class LevelInfo(open val outer: OptLevelInfo, open val owner: Symbol, stats: List[Tree])(using Context) extends OptLevelInfo:
        """ A class to help in forward reference checking"""
        override open val levelAndIndex: LevelAndIndex =
            stats.foldLeft(outer.levelAndIndex, 0): (mi, stat) =>
                val (m, idx) = mi

                m1 =
                    match stat:
                    case (stat: MemberDef): m.updated(stat.symbol, (self: @unchecked, idx))
                    case _: m

                (m1, idx + 1)
            ._1

        var maxIndex: Int := Int.MinValue
        var refSpan: Span := uninitialized
        var refSym: Symbol := uninitialized

        override open def enterReference(sym: Symbol, span: Span): Unit =
            if (sym.exists and sym.owner.isTerm):
                match levelAndIndex.get(sym):
                case Some((level, idx)) if (level.maxIndex < idx):
                    level.maxIndex := idx
                    level.refSpan := span
                    level.refSym := sym
                case _: ()

    val NoLevelInfo: OptLevelInfo = new OptLevelInfo

open class ForwardDepChecks extends MiniPhase:
    from .ForwardDepChecks import *
    from .tpd import *
    override open def phaseName: String = ForwardDepChecks.name
    override open def description: String = ForwardDepChecks.description
    override open def runsAfter: Set[String] = Set(ElimByName.name)
    private var LevelInfo: Store.Location[OptLevelInfo] := uninitialized
    private def currentLevel(using Context): OptLevelInfo = ctx.store(LevelInfo)
    override open def initContext(ctx: FreshContext): Unit = LevelInfo := ctx.addLocation(NoLevelInfo)

    override open def prepareForStats(trees: List[Tree])(using Context): Context =
        if (ctx.owner.isTerm):
            ctx.fresh.updateStore(LevelInfo, new LevelInfo(currentLevel, ctx.owner, trees))
        else: ctx

    override open def transformValDef(tree: ValDef)(using Context): ValDef =
        sym = tree.symbol
        if sym.exists and sym.owner.isTerm and not sym.`is`(Lazy):
            match currentLevel.levelAndIndex.get(sym):
            case Some((level, symIdx)) if symIdx <= level.maxIndex:
                report.error(
                    ForwardReferenceExtendsOverDefinition(sym, level.refSym),
                    ctx.source.atSpan(level.refSpan)
                )
            case _: ()
        tree

    override open def transformIdent(tree: Ident)(using Context): Ident =
        currentLevel.enterReference(tree.symbol, tree.span)
        tree

    private def checkSelfConstructorCall()(using Context): Unit =
        """ Check that self constructor call does not contain references to vals or defs
            defined later in the secondary constructor's right hand side. This is tricky
            since the complete self constructor might itself be a block that originated from
            expanding named and default parameters. In that case we have to go outwards
            and find the enclosing expression that consists of that block. Test cases in
            {pos,neg}/complex-self-call.scala.
        """
        # Find level info corresponding to constructor's RHS. This is the info of the
        # outermost LevelInfo that has the constructor as owner.
        def rhsLevelInfo(l: OptLevelInfo): OptLevelInfo =
            match l:
            case (l: LevelInfo) if l.owner == ctx.owner:
                match rhsLevelInfo(l.outer):
                case (l1: LevelInfo): l1
                case _: l
            case _: NoLevelInfo

        match rhsLevelInfo(currentLevel):
        case (level: LevelInfo):
            if level.maxIndex > 0:
                report.debuglog("refsym = " + level.refSym.showLocated)
                report.error(
                    "forward reference not allowed from self constructor invocation",
                    ctx.source.atSpan(level.refSpan)
                )
        case _: assert(False, s"{ctx.owner.showLocated}")
    end checkSelfConstructorCall

    override open def transformApply(tree: Apply)(using Context): Apply =
        if (isSelfConstrCall(tree)):
            assert(ctx.owner.isConstructor)
            if currentLevel.isInstanceOf[LevelInfo]: #[ ElimRepeated can introduce RHS of ctor which is not a block ]# checkSelfConstructorCall()
        tree

    override open def transformNew(tree: New)(using Context): New =
        currentLevel.enterReference(tree.tpe.typeSymbol, tree.span)
        tree.tpe.dealias.foreachPart:
            case TermRef(_, s: Symbol): currentLevel.enterReference(s, tree.span)
            case _: ()
        tree
end ForwardDepChecks
