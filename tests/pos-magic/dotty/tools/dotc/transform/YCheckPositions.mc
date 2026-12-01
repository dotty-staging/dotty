# package dotty.tools.dotc
# package transform
from .dotty.tools.dotc.ast import tpd, untpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.Phases import Phase, postTyperPhase
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.util import SourceFile

open class YCheckPositions extends Phase:
    """ Ycheck inlined positions"""
    from .tpd import *
    override open def phaseName: String = YCheckPositions.name
    override open def description: String = YCheckPositions.description
    #[protected]# open def run(using Context): Unit = ()  # YCheck only

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case PackageDef(pid, _) if tree.symbol.owner == defn.RootClass:
            checker =
                new TreeTraverser:
                    private var sources: List[SourceFile] := ctx.source :: Nil

                    def traverse(tree: tpd.Tree)(using Context): Unit =
                        # Check current context is correct
                        assert(ctx.source == sources.head)
                        if (not tree.isEmpty and not tree.isInstanceOf[untpd.TypedSplice] and not tree.isInstanceOf[Inlined] and ctx.typerState.isGlobalCommittable):  # TODO also check types, currently we do not add Inlined(EmptyTree, _, _) for types. We should.  # TODO check inline proxies (see tests/tun/lst)
                            if not tree.isType and not tree.symbol.`is`(InlineProxy):
                                currentSource = sources.head
                                assert(
                                    tree.source == currentSource,
                                    i"wrong source set for {tree} # {tree.uniqueId} of {tree.getClass}, set to {tree.source} but context had {currentSource}\n {tree.symbol.flagsString}"
                                )
                        # Recursively check children while keeping track of current source
                        reporting.trace(i"check pos {tree.getClass} {tree.source} {sources.head} {tree}"):
                            match tree:
                            case Inlined(_, bindings, expansion) as tree if tree.inlinedFromOuterScope:
                                assert(bindings.isEmpty)
                                old = sources
                                sources := old.tail
                                traverse(expansion)(using inlineContext(tree).withSource(sources.head))
                                sources := old
                            case Inlined(call, bindings, expansion) as tree:
                                # bindings.foreach(traverse(_)) // TODO check inline proxies (see tests/tun/lst)
                                sources := call.symbol.topLevelClass.source :: sources
                                if not isMacro(call) and not isBootstrappedPredefWithPatchedMethods(call):  # FIXME macro implementations can drop Inlined nodes. We should reinsert them after macro expansion based on the positions of the trees  # FIXME The patched symbol has a different source as the definition of Predef. Solution: define them directly in `Predef`s TASTy and do not patch (see #19231).
                                    traverse(expansion)(using inlineContext(tree).withSource(sources.head))
                                sources := sources.tail
                            case _: traverseChildren(tree)

            checker.traverse(tree)
        case _: ()

    private def isBootstrappedPredefWithPatchedMethods(call: Tree)(using Context) =
        sym = call.symbol
        (sym.`is`(Inline) and sym.owner == defn.ScalaPredefModuleClass and sym.owner.`is`(Scala2Tasty))
        or (sym == defn.ScalaPredefModuleClass and sym.`is`(Scala2Tasty))

    # The call of a macro after typer is encoded as a Select while other inlines are Ident
    # TODO remove this distinction once Inline nodes of expanded macros can be trusted (also in Inliner.inlineCallTrace)
    private def isMacro(call: Tree)(using Context) =
        call.symbol.`is`(Macro) or (call.symbol.isClass and call.tpe.derivesFrom(defn.MacroAnnotationClass))
        or (not (ctx.phase <= postTyperPhase) and call.isInstanceOf[Select])

object YCheckPositions:
    val name: String = "inlinedPositions"
    val description: String = "check inlined positions"
