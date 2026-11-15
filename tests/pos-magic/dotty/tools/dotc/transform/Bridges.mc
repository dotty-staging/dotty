# package dotty.tools
# package dotc
# package transform
from core import *
from Symbols import *
from Types import *
from Contexts import *
from Decorators import *
from Flags import *
from Scopes import *
from Phases import *
from DenotTransformers import *
from ast import untpd
from collection import mutable, immutable
from util import SrcPos
from ContextFunctionResults import contextResultCount, contextFunctionResultTypeAfter
from StdNames import nme
from Constants import Constant
from TypeErasure import transformInfo
from TypeErasure import disallowSpecializedCtx
from Erasure.Boxing import adaptClosure

class Bridges(root: ClassSymbol, thisPhase: DenotTransformer)(using Context):
    """ A helper class for generating bridge methods in class `root`."""
    from ast.tpd import *
    assert(ctx.phase == erasurePhase.next)
    private val preErasureCtx = disallowSpecializedCtx(using ctx.withPhase(erasurePhase.prev))
    private lazy val elimErasedCtx = ctx.withPhase(elimErasedValueTypePhase.next)

    private class BridgesCursor(using Context) extends OverridingPairs.Cursor(root):
        override def isSubParent(parent: Symbol, bc: Symbol)(using Context) = True

        # Never consider a bridge if there is a superclass that would contain it
        # See run/t2857.scala for a test that would break with a VerifyError otherwise.

        override def parents = Array(root.superClass)
        """ Only use the superclass of `root` as a parent class. This means
            overriding pairs that have a common implementation in a trait parent
            are also counted. This is necessary because we generate bridge methods
            only in classes, never in traits.
        """

        override def exclude(sym: Symbol) =
            not sym.isOneOf(MethodOrModule) or sym.isAllOf(Module | JavaDefined) or super.exclude(sym)

        override def canBeHandledByParent(sym1: Symbol, sym2: Symbol, parent: Symbol): Boolean =
            OverridingPairs.isOverridingPair(sym1, sym2, parent.thisType)

    val site = root.thisType
    private var toBeRemoved := immutable.Set.empty[Symbol]
    private val bridges = mutable.ListBuffer.empty[Tree]
    private val bridgesScope = newScope
    private val bridgeTarget = MutableSymbolMap[Symbol]()

    def bridgePosFor(member: Symbol): SrcPos =
        (if (member.owner == root and member.span.exists): member else: root).srcPos

    private def addBridgeIfNeeded(member: Symbol, other: Symbol) =
        """ Add a bridge between `member` and `other`, where `member` overrides `other`
            before erasure, if the following conditions are satisfied.

             - `member` and `other` have different signatures
             - there is not yet a bridge with the same name and signature in `root`.

            The bridge has the erased info of `other` and forwards to `member`.
            Additionally, if `member` and `other` do have the same signature,
            but not the same type after erasure and before elimErasedValueTypes
            issue an error: A bridge would be needed yet it would clash with the member itself.
            See neg/i1905.scala
        """
        def bridgeExists =
            bridgesScope.lookupAll(member.name).exists: bridge =>
                bridgeTarget(bridge) == member and bridge.signature == other.signature

        def info(sym: Symbol)(using Context) = sym.info

        def desc(sym: Symbol) =
            val infoStr =
                match info(sym)(using preErasureCtx):
                case ExprType(info): i": {info}"
                case info: info.show

            i"{sym}{infoStr} in {sym.owner}"

        if (member.signature == other.signature):
            if (not member.info.matches(other.info)):
                report.error(
                    em"bridge generated for member {desc(member)}\n                      |which overrides {desc(other)}\n                      |clashes with definition of the member itself; both have erased type {info(member)(using elimErasedCtx)}.\"",
                    bridgePosFor(member)
                )
        else if not inContext(preErasureCtx)(site.memberInfo(member).matches(site.memberInfo(other))):
            # Neither symbol signatures nor pre-erasure types seen from root match; this means
            # according to Scala 2 semantics there is no override.
            # A bridge might introduce a classcast exception.
            # Example where this was observed: run/i12828a.scala and MapView in stdlib213
            report.log:
                i"suppress bridge in {root} for {member} in {member.owner} and {other.showLocated} since member infos {site.memberInfo(member)} and {site.memberInfo(other)} do not match"
        else if member.`is`(JavaDefined) and not member.isPublic(using preErasureCtx) and not member.`is`(Protected) and not member.isAccessibleFrom(root.thisType)(using preErasureCtx):
            # opt: public or protected are obviously accessible

            # Don't generate a bridge that would call an inaccessible method.
            # This can happen with Java package-private methods
            # when a Scala class in a different package extends the Java class.
            # Scala's private[pkg] methods are compiled as public at the JVM level,
            # so they don't have this problem (see #25291).
            report.log(i"suppress bridge in {root} for inaccessible method {member.showLocated}")
        else if not bridgeExists: addBridge(member, other)

    private def addBridge(member: Symbol, other: Symbol) =
        """ Generate bridge between `member` and `other`"""
        val bridge =
            other.copy(owner = root, flags = (member.flags | Method | Bridge | Artifact) &~ (Accessor | ParamAccessor | CaseAccessor | Deferred | Lazy | Module), coord = bridgePosFor(member).span).enteredAfter(thisPhase).asTerm

        report.debuglog:
            i"generating bridge from {other.showLocated}: {other.info}\n             |to {member.showLocated}: {member.info} @ {member.span}\n             |bridge: {bridge.showLocated} with flags: {bridge.flagsString}"
        bridgeTarget(bridge) := member
        bridgesScope.enter(bridge)
        if (other.owner == root):
            root.delete(other)
            toBeRemoved += other
        val memberCount = contextResultCount(member)

        def etaExpand(ref: Tree, args: List[Tree])(using Context): Tree =
            """ Eta expand application `ref(args)` as needed.
                To do this correctly, we have to look at the member's original pre-erasure
                type and figure out which context function types in its result are
                not yet instantiated.
            """
            def expand(args: List[Tree], tp: Type, n: Int)(using Context): Tree =
                if n <= 0:
                    assert(ctx.typer.isInstanceOf[Erasure.Typer])
                    ctx.typer.typed(untpd.cpy.Apply(ref)(ref, args), member.info.finalResultType)
                else:
                    val mtWithoutErasedParams =
                        atPhase(erasurePhase):
                            val defn.ContextFunctionType(argTypes, resType) = (tp.dealias: @unchecked)
                            val paramInfos = argTypes.filterNot(_.hasAnnotation(defn.ErasedParamAnnot))
                            MethodType(paramInfos, resType)

                    val anonFun = newAnonFun(ctx.owner, mtWithoutErasedParams, coord = ctx.owner.coord)
                    anonFun.info := transformInfo(anonFun, anonFun.info)

                    def lambdaBody(refss: List[List[Tree]]) =
                        val refs :: Nil = (refss: @unchecked)

                        val expandedRefs =
                            match refs.map(_.withSpan(ctx.owner.span.endPos)):
                            case (Ident(nme.ALLARGS) as bunchedParam) :: Nil:
                                mtWithoutErasedParams.paramInfos.indices.toList.map: n =>
                                    bunchedParam.select(nme.primitive.arrayApply).appliedTo(Literal(Constant(n)))
                            case refs1: refs1

                        expand(args ::: expandedRefs, mtWithoutErasedParams.resType, n - 1)(using ctx.withOwner(anonFun))

                    val unadapted = Closure(anonFun, lambdaBody)
                    cpy.Block(unadapted)(unadapted.stats, adaptClosure(unadapted.expr.asInstanceOf[Closure]))
            end expand

            val otherCount = contextResultCount(other)
            val start = contextFunctionResultTypeAfter(member, otherCount)(using preErasureCtx)
            expand(args, start, memberCount - otherCount)(using ctx.withOwner(bridge))
        end etaExpand

        def bridgeRhs(argss: List[List[Tree]]) =
            assert(argss.tail.isEmpty)
            val ref = This(root).select(member)
            if member.info.isParameterless: ref  # can happen if `member` is a module
            else if memberCount == 0: ref.appliedToTermArgs(argss.head)
            else: etaExpand(ref, argss.head)

        bridges += DefDef(bridge, bridgeRhs(_).withSpan(bridge.span))

    def add(stats: List[untpd.Tree]): List[untpd.Tree] =
        """ Add all necessary bridges to template statements `stats`, and remove at the same
            time deferred methods in `stats` that are replaced by a bridge with the same signature.
        """
        val opc = inContext(preErasureCtx)(new BridgesCursor)
        while opc.hasNext:
            if not opc.overriding.`is`(Deferred): addBridgeIfNeeded(opc.overriding, opc.overridden)
            opc.next()
        if bridges.isEmpty: stats
        else: stats.filterNot(stat => toBeRemoved `contains` stat.symbol) ::: bridges.toList
