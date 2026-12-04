# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Decorators import *
from .MegaPhase import *
from .Names import *
from .Constants import Constant
from scala.compiletime import uninitialized

open class Instrumentation extends MiniPhase:
    """ The phase is enabled if the -Yinstrument option is set.
        If enabled, it counts the number of closures or allocations for each source position.
        It does this by generating a call to dotty.tools.dotc.util.Stats.doRecord.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = Instrumentation.name
    override open def description: String = Instrumentation.description
    override open def isEnabled(using Context) = ctx.settings.Yinstrument.value

    private val collectionNamesOfInterest =
        List(
            "map",
            "flatMap",
            "filter",
            "filterNot",
            "withFilter",
            "collect",
            "flatten",
            "foldLeft",
            "foldRight",
            "take",
            "reverse",
            "zip",
            "++",
            ":::",
            ":+",
            "distinct",
            "dropRight",
            "takeRight",
            "groupBy",
            "groupMap",
            "init",
            "inits",
            "interect",
            "mkString",
            "partition",
            "reverse_:::",
            "scanLeft",
            "scanRight",
            "sortBy",
            "sortWith",
            "sorted",
            "span",
            "splitAt",
            "takeWhile",
            "transpose",
            "unzip",
            "unzip3",
            "updated",
            "zipAll",
            "zipWithIndex",
            "mapConserve",
            "mapconserve",
            "filterConserve",
            "zipWithConserve",
            "mapWithIndexConserve"
        )

    private val namesOfInterest =
        collectionNamesOfInterest ++ List("::", "+=", "toString", "newArray", "box", "toCharArray", "termName", "typeName", "slice", "staticRef", "requiredClass")

    private var namesToRecord: Set[Name] := uninitialized
    private var collectionNamesToRecord: Set[Name] := uninitialized
    private var Stats_doRecord: Symbol := uninitialized
    private var Stats_doRecordSize: Symbol := uninitialized
    private var CollectionIterableClass: ClassSymbol := uninitialized

    override open def prepareForUnit(tree: Tree)(using Context): Context =
        namesToRecord := namesOfInterest.map(_.toTermName).toSet
        collectionNamesToRecord := collectionNamesOfInterest.map(_.toTermName).toSet
        StatsModule = requiredModule("dotty.tools.dotc.util.Stats")
        Stats_doRecord := StatsModule.requiredMethod("doRecord")
        Stats_doRecordSize := StatsModule.requiredMethod("doRecordSize")
        CollectionIterableClass := requiredClass("scala.collection.Iterable")
        ctx

    private def record(category: String, tree: Tree)(using Context): Tree =
        key = Literal(Constant(s"{category}@{tree.sourcePos.show}"))
        ref(Stats_doRecord).appliedTo(key, Literal(Constant(1)))

    private def recordSize(tree: Apply)(using Context): Tree =
        match tree.fun:
        case Select(qual, name) as sel if collectionNamesToRecord.contains(name) and qual.tpe.widen.derivesFrom(CollectionIterableClass):
            key =
                Literal(Constant(s"totalSize/{name} in {qual.tpe.widen.classSymbol.name}@{tree.sourcePos.show}"))

            qual1 = ref(Stats_doRecordSize).appliedTo(key, qual).cast(qual.tpe.widen)
            cpy.Apply(tree)(cpy.Select(sel)(qual1, name), tree.args)
        case _: tree

    private def ok(using Context) =
        not ctx.owner.ownersIterator.exists(_.name.toString.startsWith("Stats"))

    override open def transformDefDef(tree: DefDef)(using Context): Tree =
        sym = tree.symbol
        if ctx.settings.YinstrumentDefs.value and ok and sym.exists and not sym.isOneOf(Synthetic | Artifact):
            def icall = record(i"method/{sym.fullName}", tree)

            def rhs1 =
                match tree.rhs:
                case Block(stats, expr) as rhs: cpy.Block(rhs)(icall :: stats, expr)
                case (_: Match) | (_: If) | (_: Try) | (_: Labeled): cpy.Block(tree.rhs)(icall :: Nil, tree.rhs)
                case rhs: rhs

            cpy.DefDef(tree)(rhs = rhs1)
        else: tree

    override open def transformApply(tree: Apply)(using Context): Tree =
        match tree.fun:
        case Select(nu: New, _): cpy.Block(tree)(record(i"alloc/{nu.tpe}", tree) :: Nil, tree)
        case (ref: RefTree) if namesToRecord.contains(ref.name) and ok:
            cpy.Block(tree)(record(i"call/{ref.name}", tree) :: Nil, recordSize(tree))
        case _: tree

    override open def transformBlock(tree: Block)(using Context): Block =
        match tree.expr:
        case (_: Closure): cpy.Block(tree)(record("closure/", tree) :: tree.stats, tree.expr)
        case _: tree

object Instrumentation:
    val name: String = "instrumentation"
    val description: String = "count calls and allocations under -Yinstrument"
