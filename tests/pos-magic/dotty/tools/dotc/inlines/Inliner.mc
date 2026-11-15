# package dotty.tools
# package dotc
# package inlines
from ast import *
from core import *
from Flags import *
from Symbols import *
from Types import *
from Decorators import *
from Constants import *
from Contexts import *
import StdNames.nme
from typer import *
import Names.Name
import NameKinds.InlineBinderName
import ProtoTypes.shallowSelectionProto
import SymDenotations.SymDenotation
import Inferencing.isFullyDefined
import config.Feature
import config.Printers.inlining
import ErrorReporting.errorTree
from util import SimpleIdentitySet, SrcPos
import Nullables.computeNullableDeeply
import collection.mutable
import reporting.trace
import util.Spans.Span
import dotty.tools.dotc.transform.Splicer
import dotty.tools.dotc.transform.BetaReduce
import quoted.QuoteUtils
from staging.StagingLevel import level, spliceContext
import scala.annotation.constructorOnly

object Inliner:
    """ General support for inlining"""
    from tpd import *
    private[inlines] type DefBuffer = mutable.ListBuffer[ValOrDefDef]

    object isElideableExpr:
        """ Very similar to TreeInfo.isPureExpr, but with the following inliner-only exceptions:
            - synthetic case class apply methods, when the case class constructor is empty, are
              elideable but not pure. Elsewhere, accessing the apply method might cause the initialization
              of a containing object so they are merely idempotent.
        """
        def isStatElideable(tree: Tree)(using Context): Boolean =
            match unsplice(tree):
            case EmptyTree | TypeDef(_, _) | Import(_, _) | DefDef(_, _, _, _): True
            case ValDef(_, _, _) as vdef: if vdef.symbol.flags.`is`(Mutable): False else: apply(vdef.rhs)
            case _: False

        def apply(tree: Tree)(using Context): Boolean =
            match unsplice(tree):
            case EmptyTree | This(_) | Super(_, _) | Literal(_): True
            case Ident(_): isPureRef(tree) or tree.symbol.isAllOf(InlineParam)
            case Select(qual, _): if tree.symbol.isErased: True else: isPureRef(tree) and apply(qual)
            case New(_) | Closure(_, _, _): True
            case TypeApply(fn, _):
                val sym = fn.symbol
                if sym.isErased or sym == defn.QuotedTypeModule_of: True else: apply(fn)
            case Apply(fn, args):
                val isCaseClassApply =
                    val cls = tree.tpe.classSymbol
                    val meth = fn.symbol
                    meth.name == nme.apply and meth.flags.`is`(Synthetic) and meth.owner.linkedClass.`is`(Case) and cls.isNoInitsRealClass and funPart(fn).matchWith:
                        case Select(qual, _): qual.symbol.`is`(Synthetic)  # e.g: disallow `{ ..; Foo }.apply(..)`
                        case Ident(_) as meth: meth.symbol.`is`(Synthetic)  # e.g: allow `import Foo.{ apply => foo }; foo(..)`
                        case _: False

                if isPureApply(tree, fn): apply(fn) and args.forall(apply)
                else if (isCaseClassApply): args.forall(apply)
                else if (fn.symbol.`is`(Erased)): True
                else: False
            case Typed(expr, _): apply(expr)
            case Block(stats, expr): apply(expr) and stats.forall(isStatElideable)
            case Inlined(_, bindings, expr): apply(expr) and bindings.forall(isStatElideable)
            case NamedArg(_, expr): apply(expr)
            case _: False
    end isElideableExpr

    private class InlineCopier() extends TypedTreeCopier:
        """ InlineCopier is a more fault-tolerant copier that does not cause errors in two situations:
             - Function types in applications are undefined. This is necessary since we copy at
               the same time as establishing the proper context in which the copied tree should
               be evaluated. This matters for opaque types, see neg/i14653.scala.
             - The application is spurious (in the sense of isSpuriousApply). We leave
               the application around to be eliminated later by the inline typer.
        """
        override def Apply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): Apply =
            if fun.tpe.widen.exists and not isSpuriousApply(fun, args): super.Apply(tree)(fun, args)
            else: untpd.cpy.Apply(tree)(fun, args).withTypeUnchecked(tree.tpe)

    # InlinerMap is a TreeTypeMap with special treatment for inlined arguments:
    # They are generally left alone (not mapped further, and if they wrap a type
    # the type Inlined wrapper gets dropped.
    # As a side effect, register @nowarn annotations from annotated expressions.
    private class InlinerMap(typeMap: Type => Type, treeMap: Tree => Tree, oldOwners: List[Symbol], newOwners: List[Symbol], substFrom: List[Symbol], substTo: List[Symbol], val inlineCopier: TreeCopier)(using Context) extends TreeTypeMap(typeMap, treeMap, oldOwners, newOwners, substFrom, substTo, inlineCopier):
        override def transform(tree: Tree)(using Context): Tree =
            match tree:
            case Typed(expr, tpt):
                def loop(tpe: Type): Unit =
                    match tpe:
                    case AnnotatedType(parent, annot):
                        if annot.hasSymbol(defn.NowarnAnnot):
                            val argPos = annot.argument(0).getOrElse(tree).sourcePos
                            val conf = annot.argumentConstantString(0).getOrElse("")
                            ctx.run.nn.suppressions.registerNowarn(tree.sourcePos, expr.span)(conf, argPos)
                        else: loop(parent)
                    case _: ()

                loop(tpt.tpe)
            case _: ()
            super.transform(tree)

        override def copy(typeMap: Type => Type, treeMap: Tree => Tree, oldOwners: List[Symbol], newOwners: List[Symbol], substFrom: List[Symbol], substTo: List[Symbol])(using Context) =
            new InlinerMap(typeMap, treeMap, oldOwners, newOwners, substFrom, substTo, inlineCopier)

        override def transformInlined(tree: Inlined)(using Context) =
            if tree.inlinedFromOuterScope:
                match tree.expansion:
                case (expansion: TypeTree): expansion
                case _: tree
            else: super.transformInlined(tree)
    end InlinerMap

    object OpaqueProxy:
        def apply(ref: TermRef, cls: ClassSymbol, span: Span)(using Context): TermRef =
            def openOpaqueAliases(selfType: Type): List[(Name, Type)] =
                match selfType:
                case RefinedType(parent, rname, TypeAlias(alias)):
                    val opaq = cls.info.member(rname).symbol
                    if opaq.isOpaqueAlias: (rname, alias.stripLazyRef.asSeenFrom(ref, cls)) :: openOpaqueAliases(parent)
                    else: Nil
                case _: Nil

            val refinements = openOpaqueAliases(cls.givenSelfType)

            val refinedType =
                refinements.foldLeft(ref: Type): (parent, refinement) =>
                    RefinedType(parent, refinement._1, TypeAlias(refinement._2))

            val refiningSym = newSym(InlineBinderName.fresh(), Synthetic, refinedType, span)
            refiningSym.termRef

        def unapply(refiningRef: TermRef)(using Context): Option[TermRef] =
            val refiningSym = refiningRef.symbol
            if refiningSym.name.`is`(InlineBinderName) and refiningSym.`is`(Synthetic, butNot = InlineProxy):
                match refiningRef.info:
                case (refinedType: RefinedType):
                    match refinedType.stripRefinement:
                    case (ref: TermRef): Some(ref)
                    case _: `None`
                case _: `None`
            else: `None`
    end OpaqueProxy

    def inlinedConstToLiteral(rootTree: Tree)(using Context): Tree =
        """ A more powerful version of `constToLiteral` that also can "see through"
            `Block`, `Inlined` and `Typed` trees that are elidable (see
            `isElideableExpr`).
        """
        trace(i"inlinedConstToLiteral({rootTree})", inlining):
            def rec(tree: Tree): Tree =
                inline def recChild(subTree: Tree): Tree =
                    val res = rec(subTree)
                    if res `eq` subTree: tree else: res

                match tree:
                case Typed(expr, _) if expr.tpe `frozen_<:<` tree.tpe: recChild(expr)
                case Inlined(_, _, expr): recChild(expr)
                case Block(_, expr): recChild(expr)
                case _: constToLiteral(tree)

            if isElideableExpr(rootTree): rec(rootTree) else: constToLiteral(rootTree)

    private[inlines] def newSym(name: Name, flags: FlagSet, info: Type, span: Span)(using Context): Symbol =
        newSymbol(ctx.owner, name, flags, info, coord = span)
end Inliner

class Inliner(val call: tpd.Tree)(using Context):
    """ Produces an inlined version of `call` via its `inlined` method.

        @param  call         the original call to an inlineable method
        @param  rhsToInline  the body of the inlineable method that replaces the call.
    """
    from tpd import *
    from Inliner import *
    private val methPart = funPart(call)
    #[protected]# val callTypeArgs = typeArgss(call).flatten
    #[protected]# val callValueArgss = termArgss(call)
    #[protected]# val inlinedMethod = methPart.symbol

    private val inlineCallPrefix =
        qualifier(methPart).orElse(This(inlinedMethod.enclosingClass.asClass))

    private val callValueSkolemss: List[List[Option[SkolemType]]] =
        """ Skolems created from typing this call tree.

            ```
            trait Ctx[F[_]]
            trait Mon[F[_]]:
              type Context <: Ctx[F]
            inline def async[F[_]](using am: Mon[F]): Wrap[F, am.Context] = ???
            ```

            When TypeAssigner types `async(...)`, it skolemizes unstable `am` in the
            dependent result type, and the call tree is typed as `Wrap[F, ?1.Context]`.
            Then the inliner expands the method body and replace `am` by a proxy `am$proxy`.

            Later, when the Inlined node's type avoids that proxy,
            `TypeAssigner.InlineProxySkolem` on the binding recovers `?1` so the result
            matches the call type `Wrap[F, ?1.Context]`
            (instead of `Wrap[F, am$proxy.Context]` avoids to `Wrap[F, ?]`)
            See #26153, #26031, and #26810.
        """
        def loop(tree: Tree, skolemss: List[List[Option[SkolemType]]]): List[List[Option[SkolemType]]] =
            match tree:
            case Apply(fn, args) as app:
                val mapping = app.getAttachment(TypeAssigner.SkolemizedArgs).getOrElse(Map.empty)
                loop(fn, args.map(mapping.get) :: skolemss)
            case TypeApply(fn, _): loop(fn, skolemss)
            case _: skolemss

        loop(call, Nil)

    # Make sure all type arguments to the call are fully determined,
    # but continue if that's not achievable (or else i7459.scala would crash).
    for arg in callTypeArgs: isFullyDefined(arg.tpe, ForceDegree.flipBottom)

    private val paramBinding = mutable.Map.empty[Name, Type]
    """ A map from parameter names of the inlineable method to references of the actual arguments.
        For a type argument this is the full argument type.
        For a value argument, it is a reference to either the argument value
        (if the argument is a pure expression of singleton type), or to `val` or `def` acting
        as a proxy (if the argument is something else).
    """

    private val paramSpan = mutable.Map.empty[Name, Span]
    """ A map from parameter names of the inlineable method to spans of the actual arguments"""

    private[inlines] val paramProxy = mutable.Map.empty[Type, Type]
    """ A map from references to (type and value) parameters of the inlineable method
        to their corresponding argument or proxy references, as given by `paramBinding`.
    """

    private val externalParamProxySkolem = mutable.Map.empty[Symbol, SkolemType]
    """ A map from proxy symbols to a skolem their argument already *was*, from
        outside this call (see `callValueSkolemss` for the complementary case).
    """

    private val thisProxy = mutable.Map.empty[ClassSymbol, TermRef]
    """ A map from the classes of (direct and outer) this references in `rhsToInline`
        to references of their proxies.
        Note that we can't index by the ThisType itself since there are several
        possible forms to express what is logically the same ThisType. E.g.

           ThisType(TypeRef(ThisType(p), cls))

        vs

           ThisType(TypeRef(TermRef(ThisType(<root>), p), cls))

        These are different (wrt ==) types but represent logically the same key
    """

    private val bindingsBuf = new mutable.ListBuffer[ValOrDefDef]
    """ A buffer for bindings that define proxies for actual arguments"""

    private[inlines] def newSym(name: Name, flags: FlagSet, info: Type)(using Context): Symbol =
        Inliner.newSym(name, flags, info, call.span)

    private[inlines] def paramBindingDef(name: Name, formal: Type, arg0: Tree, buf: DefBuffer, skolem: Option[SkolemType] = `None`)(using Context): ValOrDefDef =
        """ A binding for the parameter of an inline method. This is a `val` def for
            by-value parameters and a `def` def for by-name parameters. `val` defs inherit
            inline annotations from their parameters. The generated `def` is appended
            to `buf`.
            @param name        the name of the parameter
            @param formal      the type of the parameter
            @param arg0        the argument corresponding to the parameter
            @param buf         the buffer to which the definition should be appended
            @param skolem      optional skolem from the call's dependent result type.
        """
        val isByName = formal.dealias.isInstanceOf[ExprType]

        val arg =
            def dropNameArg(arg: Tree): Tree =
                match arg:
                case NamedArg(_, arg1): arg1
                case SeqLiteral(elems, tpt): cpy.SeqLiteral(arg)(elems.mapConserve(dropNameArg), tpt)
                case _: arg

            match arg0:
            case Typed(seq, tpt) if tpt.tpe.isRepeatedParam:
                if seq.tpe.derivesFrom(defn.ArrayClass): wrapArray(dropNameArg(seq), arg0.tpe.elemType)
                else: cpy.Typed(arg0)(dropNameArg(seq), tpt)
            case arg0: dropNameArg(arg0)

        val argtpe = arg.tpe.dealiasKeepAnnots.translateFromRepeated(toArray = False)
        val argIsBottom = argtpe.isBottomTypeAfterErasure

        val bindingType =
            if argIsBottom: formal
            else if isByName: ExprType(argtpe.widen)
            else: argtpe.widen

        var bindingFlags: FlagSet := InlineProxy
        if formal.widenExpr.hasAnnotation(defn.InlineParamAnnot): bindingFlags |= Inline
        if formal.widenExpr.hasAnnotation(defn.ErasedParamAnnot): bindingFlags |= Erased
        if isByName: bindingFlags |= Method
        val boundSym = newSym(InlineBinderName.fresh(name.asTermName), bindingFlags, bindingType).asTerm

        val binding =
            local:
                var newArg := arg.changeOwner(ctx.owner, boundSym)
                if bindingFlags.`is`(Inline) and argIsBottom: newArg := Typed(newArg, TypeTree(formal.widenExpr))  # type ascribe RHS to avoid type errors in expansion. See i8612.scala
                if isByName: DefDef(boundSym, newArg) else: ValDef(boundSym, newArg)
            .withSpan(boundSym.span)

        if not argIsBottom:  # Record typer skolem on the proxy ValDef, so the `avoidingType` can avoid proxy to skolem.
            skolem.foreach(binding.putAttachment(TypeAssigner.InlineProxySkolem, _))
            # Or, if the argument's own type is already some other skolem (generated by some external call), record that separately.
            if skolem.isEmpty:
                match argtpe:
                case (sk: SkolemType): externalParamProxySkolem(binding.symbol) := sk
                case _: ()
        inlining.println(i"parameter binding: {binding}, {argIsBottom}")
        buf += binding
        binding

    private def isReconstructible(tp: Type): Boolean =
        """ Can `singleton` reconstruct a tree from this type alone?
            A TermRef such as `C#field` does not retain its receiver, even if the
            original argument is an idempotent path or the field has a singleton type.
        """
        match tp.dealias:
        case (tp: TermRef): prefixIsElidable(tp) or isReconstructible(tp.prefix)
        case (_: ThisType) | (_: ConstantType): True
        case SuperType(qual, _): isReconstructible(qual)
        case _: False

    private def computeParamBindings(tp: Type, targs: List[Tree], argss: List[List[Tree]], formalss: List[List[Type]], skolemss: List[List[Option[SkolemType]]], buf: DefBuffer): Boolean =
        """ Populate `paramBinding` and `buf` by matching parameters with
            corresponding arguments. `bindingbuf` will be further extended later by
            proxies to this-references. Issue an error if some arguments are missing.
        """
        match tp:
        case (tp: PolyType):
            tp.paramNames.lazyZip(targs).foreach: (name, arg) =>
                paramSpan(name) := arg.span
                paramBinding(name) := arg.tpe.stripTypeVar
            computeParamBindings(
                tp.resultType,
                targs.drop(tp.paramNames.length),
                argss,
                formalss,
                skolemss,
                buf,
            )
        case (tp: MethodType):
            if argss.isEmpty:
                report.error(em"missing arguments for inline method {inlinedMethod}", call.srcPos)
                False
            else:
                val skolems = skolemss.headOption.getOrElse(List.fill(argss.head.length)(`None`))
                tp.paramNames.lazyZip(formalss.head).lazyZip(argss.head).lazyZip(skolems).foreach: (name, formal, arg, skolem) =>
                    paramSpan(name) := arg.span
                    paramBinding(name) :=
                        match arg.tpe.dealias:
                        case (tp: SingletonType) if isIdempotentPath(arg) and isReconstructible(tp): arg.tpe
                        case _: paramBindingDef(name, formal, arg, buf, skolem).symbol.termRef
                computeParamBindings(tp.resultType, targs, argss.tail, formalss.tail, skolemss.tail, buf)
        case _:
            assert(targs.isEmpty)
            assert(argss.isEmpty)
            assert(skolemss.isEmpty)
            True

    private def classNestingLevel(cls: Symbol) = cls.ownersIterator.count(_.isClass)
    """ The number of enclosing classes of this class, plus one"""

    # Compute val-definitions for all this-proxies and append them to `bindingsBuf`
    #[protected]# def computeThisBindings() =
        # All needed this-proxies, paired-with and sorted-by nesting depth of
        # the classes they represent (innermost first)
        val sortedProxies =
            thisProxy.toList.map((cls, proxy) => (classNestingLevel(cls), proxy.symbol, cls)).sortBy(-_._1)

        def outerSelect(prefix: Tree, prefixCls: Symbol, hops: Int, info: Type) =
            val tpt = TypeTree(adaptToPrefix(prefixCls.appliedRef))
            val qual = Typed(prefix, tpt)
            qual.outerSelect(hops, info)

        var lastSelf: Symbol := NoSymbol
        var lastCls: Symbol := NoSymbol
        var lastLevel: Int := 0
        for (level, selfSym, cls) in sortedProxies:
            val rhs =
                match selfSym.info.dealias:
                case (info: TermRef) if info.isStable and (lastSelf.exists or isPureExpr(inlineCallPrefix)):
                    # If this is the first proxy, optimize to `ref(info)` only if call prefix is pure.
                    # Otherwise we might forget side effects. See run/i12829.scala.
                    ref(info)
                case info:
                    val rhsClsSym = info.widenDealias.classSymbol
                    if rhsClsSym.`is`(Module) and rhsClsSym.isStatic: ref(rhsClsSym.sourceModule)
                    else if lastSelf.exists: outerSelect(ref(lastSelf), lastCls, lastLevel - level, selfSym.info)
                    else:
                        val pre =
                            match inlineCallPrefix:
                            case Super(qual, _): qual
                            case pre: pre

                        val preLevel = classNestingLevel(inlinedMethod.owner)
                        if preLevel > level:
                            outerSelect(pre, inlinedMethod.owner.enclosingClass, preLevel - level, selfSym.info)
                        else: pre

            val binding =
                accountForOpaques:
                    ValDef(selfSym.asTerm, QuoteUtils.changeOwnerOfTree(rhs, selfSym), inferred = True).withSpan:
                        selfSym.span

            bindingsBuf += binding
            inlining.println(i"proxy at {level}: {selfSym} = {bindingsBuf.last}")
            lastSelf := selfSym
            lastLevel := level
            lastCls := cls

    private val opaqueProxies = new mutable.ListBuffer[(TermRef, TermRef)]
    """ A list of pairs between TermRefs appearing in thisProxy bindings that
        refer to objects with opaque type aliases and local proxy symbols
        that contain refined versions of these TermRefs where the aliases
        are exposed.
    """

    #[protected]# def hasOpaqueProxies = opaqueProxies.nonEmpty

    private def mapRef(ref: TermRef): Option[TermRef] =
        """ Map first halves of opaqueProxies pairs to second halves, using =:= as equality"""
        opaqueProxies.collectFirst:
            case (`from`, to) if `from`.symbol == ref.symbol and `from` =:= ref: to

    private def mapRefBack(ref: TermRef): Option[TermRef] =
        opaqueProxies.collectFirst:
            case (`from`, to) if to.symbol == ref.symbol and to =:= ref: `from`

    private def addOpaqueProxies(tp: Type, span: Span, forThisProxy: Boolean)(using Context): Unit =
        """ If `tp` contains TermRefs that refer to objects with opaque
            type aliases, add proxy definitions to `opaqueProxies` that expose these aliases.
        """
        val foreachTpPart =
            (p: Type => Unit) =>
                if forThisProxy:
                    # Performs operations on all parts of this type, outside of the applied type arguments
                    new ForeachAccumulator(p, StopAt.`None`):
                        override def apply(x: Unit, tp: Type) =
                            match tp:
                            case AppliedType(tycon, _): super.apply(x, tycon)
                            case other: super.apply(x, other)
                    .apply((), tp)
                else: tp.foreachPart(p)

        foreachTpPart:
            case (ref: TermRef):
                for cls in ref.widen.baseClasses:
                    if cls.containsOpaques and (forThisProxy or inlinedMethod.isContainedIn(cls)) and mapRef(ref).isEmpty:
                        val refiningRef = OpaqueProxy(ref, cls, call.span)
                        val refiningSym = refiningRef.symbol.asTerm
                        val refinedType = refiningRef.info

                        val refiningDef =
                            ValDef(refiningSym, tpd.ref(ref).cast(refinedType), inferred = True).withSpan(span)

                        inlining.println(i"add opaque alias proxy {refiningDef} for {ref} in {tp}")
                        bindingsBuf += refiningDef
                        opaqueProxies += (ref, refiningSym.termRef)
            case _: ()

    private val mapOpaques =
        """ Map all TermRefs that match left element in `opaqueProxies` to the
            corresponding right element.
        """
        TreeTypeMap(typeMap =
            new TypeMap:
                override def stopAt = StopAt.Package

                def apply(t: Type) =
                    mapOver:
                        match t:
                        case (ref: TermRef): mapRef(ref).getOrElse(ref)
                        case _: t
        )

    #[protected]# val mapBackToOpaques =
        """ Map back all TermRefs that match the right element in `opaqueProxies` to the
            corresponding left element.
            E.g. for a previously created
             `val proxy$1 = Time {type OpaqueInt = Int}` as part of the ongoing inlining
            a `List[proxy$1.OpaqueInt]` will be mapped back into a `List[Time.OpaqueInt]`.
        """
        TreeTypeMap(typeMap =
            new TypeMap:
                override def stopAt = StopAt.Package

                def apply(t: Type) =
                    mapOver:
                        match t:
                        case (ref: TermRef): mapRefBack(ref).getOrElse(ref)
                        case _: t
        )

    private def accountForOpaques(binding: ValDef)(using Context): ValDef =
        """ If `binding` contains TermRefs that refer to objects with opaque
            type aliases, add proxy definitions that expose these aliases
            and substitute such TermRefs with theproxies. Example from pos/opaque-inline1.scala:

            object refined:
              opaque type Positive = Int
              inline def Positive(value: Int): Positive = f(value)
              def f(x: Positive): Positive = x
            def run: Unit = { val x = 9; val nine = refined.Positive(x) }

            This generates the following proxies:

              val $proxy1: refined.type{type Positive = Int} =
                refined.$asInstanceOf$[refined.type{type Positive = Int}]
              val refined$_this: ($proxy1 : refined.type{Positive = Int}) =
                $proxy1

            and every reference to `refined` in the inlined expression is replaced by
            `refined_$this`.
        """
        addOpaqueProxies(binding.symbol.info, binding.span, forThisProxy = True)
        if opaqueProxies.isEmpty: binding
        else:
            binding.symbol.info := mapOpaques.typeMap(binding.symbol.info)
            mapOpaques.transform(binding).asInstanceOf[ValDef].showing(
                i"transformed this binding exposing opaque aliases: {result}",
                inlining,
            )
    end accountForOpaques

    private def mapOpaquesInValueArg(arg: Tree)(using Context): Tree =
        """ If value argument contains references to objects that contain opaque types,
            map them to their opaque proxies.
        """
        val argType = arg.tpe.widenDealias
        addOpaqueProxies(argType, arg.span, forThisProxy = False)
        if opaqueProxies.nonEmpty:
            val mappedType = mapOpaques.typeMap(argType)
            if mappedType `ne` argType: arg.cast(AndType(arg.tpe, mappedType)) else: arg
        else: arg

    #[protected]# def canElideThis(tpe: ThisType): Boolean =
        inlineCallPrefix.tpe == tpe and ctx.owner.isContainedIn(tpe.cls) or tpe.cls.isContainedIn(inlinedMethod) or tpe.cls.`is`(Package)
        or tpe.cls.isStaticOwner and not (tpe.cls.seesOpaques and inlinedMethod.isContainedIn(tpe.cls))

    private def adaptToPrefix(tp: Type) = tp.asSeenFrom(inlineCallPrefix.tpe, inlinedMethod.owner)
    def thisTypeProxyExists = not thisProxy.isEmpty

    val thisTypeUnpacker =
        """ Maps a type that includes a thisProxy (e.g. `TermRef(NoPrefix,val Foo$_this)`)
            by reading the defTree belonging to that thisProxy (`val Foo$_this: Foo.type = AnotherProxy`)
            back into its original reference (`AnotherProxy`, which is directly or indirectly a refinement on `Foo`)

            Usually when we end up with another proxy like this, we will be able to further unwrap it back
            into `Foo` with mapBackToOpaques, but, for nested transparent inline calls, `AnotherProxy` will be
            a proxy created by inlining the outer calls, that we might not be able to further unwrap this way
            (as those proxies will not be a part of opaqueProxies created during this inlining).
            We leave that as it is and treat this behavior as intended (see documentation with an example in
            `Opaque Types in Transparent Inline Methods` section in `opaques-details.md`),
            as we might need those opaques to have visible right hand sides for successful
            typechecking of the outer inline call.
        """
        TreeTypeMap(typeMap =
            new TypeMap:
                override def stopAt = StopAt.Package

                def apply(t: Type) =
                    mapOver:
                        match t:
                        case (a: TermRef) if thisProxy.values.exists(_ == a):
                            match a.termSymbol.defTree:
                            case untpd.ValDef(a, tpt, _): tpt.tpe
                        case _: t
        )

    def unpackProxiesFromResultType(inlined: Inlined): Type =
        """ Returns the result type of the Inlined code block after removing thisProxy and opaqueProxy TermRefs.
            E.g. for an Inlined tree returning Block of type `Option[Foo$_this.OpaqueInt]`,
            and for proxies:
            ```
            val $proxy1: Foo.type{type OpaqueInt = Int} = = ...
            val Foo$_this: ($proxy1 : Foo.type{type OpaqueInt = Int}) = ...
            ```
            the method will return: `Foo.OpaqueInt`
        """
        if thisTypeProxyExists:
            val unpacked = mapBackToOpaques.typeMap(thisTypeUnpacker.typeMap(inlined.expansion.tpe))
            # base inlined.tpe always avoids bindings in it's type (behavior built-in to the
            # Inlined(...) constructor) so we do that here too
            TypeAssigner.avoidingType(unpacked, inlined.bindings)
        else: inlined.tpe

    private def registerType(tpe: Type): Unit =
        """ Populate `thisProxy` and `paramProxy` as follows:

            1a. If given type refers to a static this, thisProxy binds it to corresponding global reference,
            1b. If given type refers to an instance this to a class that is not contained in the
                inline method, create a proxy symbol and bind the thistype to refer to the proxy.
                The proxy is not yet entered in `bindingsBuf`; that will come later.
            2.  If given type refers to a parameter, make `paramProxy` refer to the entry stored
                in `paramNames` under the parameter's name. This roundabout way to bind parameter
                references to proxies is done because  we don't know a priori what the parameter
                references of a method are (we only know the method's type, but that contains TypeParamRefs
                and MethodParams, not TypeRefs or TermRefs.
        """
        match tpe:
        case (tpe: ThisType) if not canElideThis(tpe) and not thisProxy.contains(tpe.cls):
            val proxyName = s"{tpe.cls.name}_this".toTermName

            val proxyType =
                match inlineCallPrefix.tpe.dealias.tryNormalize:
                case typeMatchResult if typeMatchResult.exists: typeMatchResult
                case _: adaptToPrefix(tpe).widenIfUnstable

            thisProxy(tpe.cls) := newSym(proxyName, InlineProxy, proxyType).termRef
            for param in tpe.cls.typeParams: paramProxy(param.typeRef) := adaptToPrefix(param.typeRef)
        # this test is needed to rule out nested LambdaTypeTree parameters
        # with the same name as the method's parameters. Note that the nested
        # LambdaTypeTree parameters also have the inlineMethod as owner. C.f. i13460.scala.
        case (tpe: NamedType) if tpe.symbol.`is`(Param) and tpe.symbol.owner == inlinedMethod and (tpe.symbol.isTerm or inlinedMethod.paramSymss.exists(_.contains(tpe.symbol))) and not paramProxy.contains(tpe):
            match paramBinding.get(tpe.name):
            case Some(bound): paramProxy(tpe) := bound
            case _: ()  # can happen for params bound by type-lambda trees.
            # The widened type may contain param types too (see tests/pos/i12379a.scala)
            if tpe.isTerm: registerType(tpe.widenTermRefExpr)
        case _: ()

    private val registerTypes =
        new TypeTraverser:
            override def stopAt = StopAt.Package

            override def traverse(t: Type) =
                registerType(t)
                traverseChildren(t)

    private def registerLeaf(tree: Tree): Unit =
        """ Register type of leaf node"""
        match tree:
        case (_: This) | (_: Ident) | (_: TypeTree): registerTypes.traverse(tree.typeOpt)
        case (tree: Quote): registerTypes.traverse(tree.bodyType)
        case _: ()

    #[protected]# def integrate(tree: Tree, originalOwner: Symbol)(using Context): Tree =
        # assertAllPositioned(tree)   // debug
        tree.changeOwner(originalOwner, ctx.owner)
    """ Make `tree` part of inlined expansion. This means its owner has to be changed
        from its `originalOwner`, and, if it comes from outside the inlined method
        itself, it has to be marked as an inlined argument.
    """

    def tryConstValue(tpe: Type): Tree =
        match TypeComparer.constValue(tpe):
        case Some(c): Literal(c).withSpan(call.span)
        case _: EmptyTree

    val reducer = new InlineReducer(self)

    #[protected]# class InlinerTypeMap extends DeepTypeMap:
        override def stopAt = if opaqueProxies.isEmpty: StopAt.Static else: StopAt.Package

        def apply(t: Type) =
            match t:
            case (t: ThisType): thisProxy.get(t.cls).getOrElse(t)
            case (t: TypeRef): paramProxy.getOrElse(t, mapOver(t))
            case (t: SingletonType):
                if t.termSymbol.isAllOf(InlineParam): apply(t.widenTermRefExpr)
                else: paramProxy.getOrElse(t, mapOver(t))
            case t: mapOver(t)

    #[protected]# class InlinerTreeMap extends (Tree => Tree):
        def apply(tree: Tree) =
            match tree:
            case (tree: This):
                match tree.tpe:
                case (thistpe: ThisType):
                    match thisProxy.get(thistpe.cls):
                    case Some(t):
                        val thisRef = ref(t).withSpan(call.span)
                        inlinedFromOutside(thisRef)(tree.span)
                    case `None`: tree
                case _: tree
            case (tree: Ident):
                #[ Span of the argument. Used when the argument is inlined directly without a binding ]#
                def argSpan =  # From type match
                    if (tree.name == nme.WILDCARD): tree.span
                    else:
                        val sym = tree.symbol
                        if sym.isTypeParam and sym.owner.isClass: tree.span else: paramSpan(tree.name)  # TODO is this the correct span

                val inlinedCtx = ctx.withSource(inlinedMethod.topLevelClass.source)
                match paramProxy.get(tree.tpe):
                case Some(t) if tree.isTerm and t.isSingleton:
                    val inlinedSingleton = singleton(t).withSpan(argSpan)
                    inlinedFromOutside(inlinedSingleton)(tree.span)
                case Some(t) if tree.isType:
                    inlinedFromOutside(new InferredTypeTree.withType(t).withSpan(argSpan))(tree.span)
                case _: tree
            case Select(qual: This, name) as tree if tree.symbol.`is`(Private) and tree.symbol.isInlineMethod:
                # This inline method refers to another (private) inline method (see tests/pos/i14042.scala).
                # We insert upcast to access the private inline method once inlined. This makes the selection
                # keep the symbol when re-typechecking in the InlineTyper. The method is inlined and hence no
                # reference to a private method is kept at runtime.
                cpy.Select(tree)(qual.asInstance(qual.tpe.widen), name)
            case (tree: TypeTree) if Feature.ccEnabled:
                # cc.Setup.setupTraverser.transformTT creates scope-dependent capture types,
                # cached by tree identity in transform.Recheck.Rechecker.nuTypes. Sharing a
                # TypeTree would reuse the definition's (or another call's) capture roots
                # in this expansion. See tests/pos-custom-args/captures/inline-result-captures.scala.
                tree.cloneIn(tree.source)
            case tree: tree

        private def inlinedFromOutside(tree: Tree)(span: Span): Tree =
            Inlined(EmptyTree, Nil, tree)(using ctx.withSource(inlinedMethod.topLevelClass.source)).withSpan:
                span

    #[protected]# val inlinerTypeMap: InlinerTypeMap = InlinerTypeMap()
    #[protected]# val inlinerTreeMap: InlinerTreeMap = InlinerTreeMap()
    #[protected]# def substFrom: List[Symbol] = Nil
    #[protected]# def substTo: List[Symbol] = Nil
    #[protected]# def inlineCopier: TreeCopier = InlineCopier()

    #[protected]# def inlineCtx(inlineTyper: InlineTyper)(using Context): Context =
        inlineContext(Inlined(call, Nil, ref(defn.Predef_undefined))).fresh.setTyper(inlineTyper).setNewScope

    def inlined(rhsToInline: tpd.Tree)(using Context): (List[MemberDef], Tree) =
        """ The Inlined node representing the inlined call"""
        inlining.println(i"-----------------------\nInlining {call}\nWith RHS {rhsToInline}")

        def paramTypess(call: Tree, acc: List[List[Type]]): List[List[Type]] =
            match call:
            case Apply(fn, args):
                fn.tpe.widen.matchWith:
                    case (mt: MethodType): paramTypess(fn, mt.instantiateParamInfos(args.tpes) :: acc)
                    case _: Nil
            case TypeApply(fn, _): paramTypess(fn, acc)
            case _: acc

        val paramBindings =
            val mappedCallValueArgss = callValueArgss.nestedMapConserve(mapOpaquesInValueArg)
            if mappedCallValueArgss `ne` callValueArgss:
                inlining.println(i"mapped value args = {mappedCallValueArgss.flatten}%, %")
            val paramBindingsBuf = new DefBuffer
            # Compute bindings for all parameters, appending them to bindingsBuf
            if not computeParamBindings(inlinedMethod.info, callTypeArgs, mappedCallValueArgss, paramTypess(call, Nil), callValueSkolemss, paramBindingsBuf):
                return (Nil, EmptyTree)
            paramBindingsBuf.toList
        end paramBindings

        # make sure prefix is executed if it is impure
        if not isIdempotentExpr(inlineCallPrefix): registerType(inlinedMethod.owner.thisType)
        # Register types of all leaves of inlined body so that the `paramProxy` and `thisProxy` maps are defined.
        rhsToInline.foreachSubTree(registerLeaf)
        # Compute bindings for all this-proxies, appending them to bindingsBuf
        computeThisBindings()
        # Parameter bindings come after this bindings, reflecting order of evaluation
        bindingsBuf ++= paramBindings
        val inlineTyper = new InlineTyper(ctx.reporter.errorCount)
        val inlineCtx = self.inlineCtx(inlineTyper)
        # A tree type map to prepare the inlined body for typechecked.
        # The translation maps references to `this` and parameters to
        # corresponding arguments or proxies on the type and term level. It also changes
        # the owner from the inlined method to the current owner.

        # This is reused through InlineTraitAncestors for inline traits, so inlinedMethod might not exist there
        val oldOwners = if (inlinedMethod.exists): inlinedMethod :: Nil else: Nil
        val newOwners = if (inlinedMethod.exists): ctx.owner :: Nil else: Nil

        val inliner =
            new InlinerMap(typeMap = inlinerTypeMap, treeMap = inlinerTreeMap, oldOwners = oldOwners, newOwners = newOwners, substFrom = substFrom, substTo = substTo, inlineCopier = inlineCopier)(using inlineCtx)

        inlining.println:
            i"inliner transform with\n         |thisProxy = {thisProxy.toList.map(_._1)}%, % --> {thisProxy.toList.map(_._2)}%, %\n         |paramProxy = {paramProxy.toList.map(_._1.typeSymbol.showLocated)}%, % --> {paramProxy.toList.map(_._2)}%, %"
        # Apply inliner to `rhsToInline`, split off any implicit bindings from result, and
        # make them part of `bindingsBuf`. The expansion is then the tree that remains.
        val expansion = inliner.transform(rhsToInline)

        def issueError() =
            match callValueArgss:
            case (msgArg :: Nil) :: Nil:
                val message =
                    match msgArg.tpe:
                    case ConstantType(Constant(msg: String)): msg.toMessage
                    case _: em"A literal string is expected as an argument to `compiletime.error`. Got {msgArg}"

                # Usually `error` is called from within a rewrite method. In this
                # case we need to report the error at the point of the outermost enclosing inline
                # call. This way, a defensively written rewrite method can always
                # report bad inputs at the point of call instead of revealing its internals.
                val callToReport = if (enclosingInlineds.nonEmpty): enclosingInlineds.last else: call
                val ctxToReport = ctx.outersIterator.dropWhile(enclosingInlineds(using _).nonEmpty).next()
                # The context in which we report should still use the existing context reporter
                val ctxOrigReporter = ctxToReport.fresh.setReporter(ctx.reporter)
                inContext(ctxOrigReporter)(report.error(message, callToReport.srcPos))
            case _: ()

        def treeSize(x: Any): Int =
            """ The number of nodes in this tree, excluding code in nested inline
                calls and annotations of definitions.
            """
            var siz := 0
            match x:
            case (x: Trees.Inlined[_]): ()
            case (x: Positioned):
                var i := 0
                while i < x.productArity:
                    siz += treeSize(x.productElement(i))
                    i += 1
            case (x: List[_]):
                var xs := x
                while xs.nonEmpty:
                    siz += treeSize(xs.head)
                    xs := xs.tail
            case _: ()
            siz

        trace(i"inlining {call}", inlining, show = True):
            # The normalized bindings collected in `bindingsBuf`
            bindingsBuf.mapInPlace: binding =>
                # Set trees to symbols allow macros to see the definition tree.
                # This is used by `underlyingArgument`.
                val binding1 = reducer.normalizeBinding(binding)(using inlineCtx).setDefTree
                binding1.foreachSubTree:
                    case (tree: MemberDef): tree.setDefTree
                    case _: ()
                binding1
            # Run a typing pass over the inlined tree. See InlineTyper for details.
            val expansion1 = inlineTyper.typed(expansion)(using inlineCtx)
            if (ctx.settings.verbose.value):
                inlining.println(i"to inline = {rhsToInline}")
                inlining.println(i"original bindings = {bindingsBuf.toList}%\n%")
                inlining.println(i"original expansion = {expansion1}")
            # Drop unused bindings
            val (finalBindings, finalExpansion) = dropUnusedDefs(bindingsBuf.toList, expansion1)
            if (inlinedMethod == defn.Compiletime_error): issueError()
            addInlinedTrees(treeSize(finalExpansion))
            (finalBindings, finalExpansion)
    end inlined

    private object InlineableArg:
        """ An extractor for references to inlineable arguments. These are :
             - by-value arguments marked with `inline`
             - all by-name arguments
        """
        lazy val paramProxies = paramProxy.values.toSet

        def unapply(tree: Trees.Ident[?])(using Context): Option[Tree] =
            def search(buf: DefBuffer) = buf.find(_.name == tree.name)
            if (paramProxies.contains(tree.typeOpt)):
                match search(bindingsBuf):
                case Some(bind: ValOrDefDef) if bind.symbol.`is`(Inline): Some(integrate(bind.rhs, bind.symbol))
                case _: `None`
            else: `None`

    private[inlines] def tryInlineArg(tree: Tree)(using Context): Tree =
        match tree:
        case InlineableArg(rhs):
            inlining.println(i"inline arg {tree} -> {rhs}")
            rhs
        case _: EmptyTree

    class InlineTyper(initialErrorCount: Int, @constructorOnly nestingLevel: Int = ctx.nestingLevel + 1) extends ReTyper(nestingLevel):
        """ A typer for inlined bodies. Beyond standard typing, an inline typer performs
            the following functions:

            1. Implement constant folding over inlined code
            2. Selectively expand ifs with constant conditions
            3. Inline arguments that are by-name closures
            4. Make sure inlined code is type-correct.
            5. Make sure that the tree's typing is idempotent (so that future -Ycheck passes succeed)
        """
        from reducer import *

        override def ensureAccessible(tpe: Type, superAccess: Boolean, pos: SrcPos)(using Context): Type =
            match tpe:
            case (tpe: NamedType) if tpe.symbol.exists and not tpe.symbol.isAccessibleFrom(tpe.prefix, superAccess):
                match tpe.info:
                case TypeAlias(alias): return ensureAccessible(alias, superAccess, pos)
                case (info: ConstantType) if tpe.symbol.isStableMember: return info
                case _: ()
            case _: ()
            super.ensureAccessible(tpe, superAccess, pos)

        override def index(trees: List[untpd.Tree])(using Context): Context =
            """ Enter implicits in scope so that they can be found in implicit search.
                This is important for non-transparent inlines
            """
            for case (tree: untpd.MemberDef) in trees:
                if tree.symbol.isOneOf(Flags.GivenOrImplicit): ctx.scope.openForMutations.enter(tree.symbol)
            ctx

        override def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
            val locked = ctx.typerState.ownedVars
            val tree0 = tryInlineArg(tree.asInstanceOf[tpd.Tree]) `orElse` super.typedIdent(tree, pt)
            val tree1 = inlineIfNeeded(tree0, pt, locked)
            match tree1:
            case (id: Ident) if tpd.needsSelect(id.tpe):
                inlining.println(i"expanding {id} to selection")
                ref(id.tpe.asInstanceOf[TermRef]).withSpan(id.span)
            case _: tree1

        override def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
            val locked = ctx.typerState.ownedVars
            val qual1 = typed(tree.qualifier, shallowSelectionProto(tree.name, pt, self, tree.nameSpan))
            # Make sure that the named type has the correct denotation.
            # For instance in tests/pos/i22070 when we type `Featureful[?]#toFeatures`,
            # `selectionType` will skolemize the prefix, find the denotation,
            # and then set that denotation for the `TermRef(Featureful[?], symbol toFeatures)`.
            val reselectedType = selectionType(tree, qual1)

            def isConcreteImplementationOf(reselected: Symbol, overridden: Symbol)(using Context): Boolean =
                reselected.isTerm and not reselected.`is`(Deferred) and overridden.owner.isClass
                and reselected.overriddenSymbol(overridden.owner.asClass) == overridden

            def concreteImplementation(tp: Type, overridden: Symbol)(using Context) =
                match tp:
                case (tp: NamedType):
                    val candidates =
                        tp.denot.alternatives.filter(alt => isConcreteImplementationOf(alt.symbol, overridden))

                    match candidates:
                    case candidate :: Nil: Some(candidate)
                    case _: `None`
                case _: `None`

            val select = untpd.cpy.Select(tree)(qual1, tree.name)

            val resNoReduce =
                if tree.symbol.isAllOf(DeferredInline) and reselectedType.exists:
                    match concreteImplementation(reselectedType, tree.symbol):
                    case Some(implementation):
                        val implementationType =
                            match reselectedType:
                            case (reselectedType: NamedType): reselectedType.prefix.select(tree.name, implementation)
                            case _: reselectedType

                        select.withType(implementationType)
                    case `None`: select.withType(tree.typeOpt)
                else: select.withType(tree.typeOpt)

            val reducedProjection = reducer.reduceProjection(resNoReduce)
            if reducedProjection.isType:
                #if the projection leads to a typed tree then we stop reduction
                resNoReduce
            else:
                val res = inlinedConstToLiteral(reducedProjection)
                if resNoReduce `ne` res: typed(res, pt)  # redo typecheck if reduction changed something
                else if res.symbol.isInlineMethod: inlineIfNeeded(res, pt, locked)
                else:
                    ensureAccessible(res.tpe, tree.qualifier.isInstanceOf[untpd.Super], tree.srcPos)
                    res

        override def typedIf(tree: untpd.If, pt: Type)(using Context): Tree =
            val condCtx = if tree.isInline: ctx.addMode(Mode.ForceInline) else: ctx
            match typed(tree.cond, defn.BooleanType)(using condCtx):
            case ConstantValue(b: Boolean) as cond1:
                val selected0 = if (b): tree.thenp else: tree.elsep
                val selected = if (selected0.isEmpty): tpd.unitLiteral else: typed(selected0, pt)
                if (isIdempotentExpr(cond1)): selected else: Block(cond1 :: Nil, selected)
            case cond1:
                if (tree.isInline):
                    errorTree(
                        tree,
                        em"Cannot reduce `inline if` because its condition is not a constant value: {cond1}",
                    )
                else:
                    cond1.computeNullableDeeply()
                    val if1 = untpd.cpy.If(tree)(cond = untpd.TypedSplice(cond1))
                    super.typedIf(if1, pt)

        override def typedValDef(vdef: untpd.ValDef, sym: Symbol)(using Context): Tree =
            val vdef1 =
                if sym.`is`(Inline):
                    val rhs = inlinedConstToLiteral(typed(vdef.rhs))
                    sym.info := rhs.tpe
                    untpd.cpy.ValDef(vdef)(vdef.name, untpd.TypeTree(rhs.tpe), untpd.TypedSplice(rhs))
                else:
                    # If the declared type is a still-undisambiguated singleton reference over
                    # an overloaded member, typing the RHS below would use it as the
                    # expected type, and `typedSelect`'s raw member lookup can install an
                    # ambiguous denotation onto it as a side effect, later failing the conformance
                    # check. Settle it to the sole non-method alternative up front instead, inverting
                    # the TreePickler pickling optimisation for NotAMethod TermRefs (where, like here,
                    # they aren't assigned a Signature, and aren't tied to a Symbol, using Name
                    # designator instead).
                    match vdef.tpt.typeOpt:
                    case (tp: TermRef) if tp.designator.isInstanceOf[Name]:
                        match tp.prefix.member(tp.name).altsWith(_.info.isParameterless):
                        case alt :: Nil:
                            val fixed = TermRef(tp.prefix, tp.name, alt)
                            sym.info := fixed
                            untpd.cpy.ValDef(vdef)(vdef.name, untpd.TypeTree(fixed), vdef.rhs)
                        case _: vdef
                    case _: vdef

            super.typedValDef(vdef1, sym)

        override def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree =
            val locked = ctx.typerState.ownedVars
            specializeEq:
                inlineIfNeeded(inlinedConstToLiteral(BetaReduce(super.typedApply(tree, pt))), pt, locked)

        override def isAcceptedSpuriousApply(fun: Tree, args: List[untpd.Tree])(using Context): Boolean =
            tpd.isSpuriousApply(fun, args)

        override def typedTypeApply(tree: untpd.TypeApply, pt: Type)(using Context): Tree =
            val locked = ctx.typerState.ownedVars

            val tree1 =
                inlineIfNeeded(inlinedConstToLiteral(BetaReduce(super.typedTypeApply(tree, pt))), pt, locked)

            if tree1.symbol == defn.QuotedTypeModule_of: ctx.compilationUnit.needsStaging := True
            tree1

        override def typedQuote(tree: untpd.Quote, pt: Type)(using Context): Tree =
            match super.typedQuote(tree, pt):
            case Quote(Splice(inner), _): inner
            case tree1:
                ctx.compilationUnit.needsStaging := True
                tree1

        override def typedSplice(tree: untpd.Splice, pt: Type)(using Context): Tree =
            match super.typedSplice(tree, pt):
            case Splice(expr) as tree1 if level == 0 and not hasInliningErrors and not ctx.usedBestEffortTasty:
                val expanded = expandMacro(expr, tree1.srcPos)
                if not expanded.tpe.isError: transform.TreeChecker.checkMacroGeneratedTree(tree1, expanded)
                val res = typedExpr(expanded)  # Inline calls and constant fold code generated by the macro

                # We dealias opaque types because their aliases might not be visible
                # at the expansion site. See `tests/run-macros/opaque-inline`.
                val dealiasOpaques =
                    new TypeMap:
                        def apply(tp: Type): Type =
                            match tp:
                            case (tp: TypeRef) if tp.typeSymbol.isOpaqueAlias:
                                val sym = tp.typeSymbol
                                apply(sym.opaqueAlias.asSeenFrom(tp.prefix, sym.owner))
                            case (tp: TypeRef) if tp.typeSymbol.isAliasType:
                                val tp1 = tp.dealias
                                if tp1 `eq` tp: tp else: apply(tp1)
                            case _: mapOver(tp)

                val actualTp = dealiasOpaques(res.tpe)
                val expectedTp = dealiasOpaques(tree1.tpe)
                if actualTp `frozen_<:<` expectedTp: res
                else:
                    errorTree(
                        tree1,
                        em"Macro expansion has type {actualTp}, which does not conform to the expected type {expectedTp}",
                    )
            case tree1: tree1

        override def typedMatch(tree: untpd.Match, pt: Type)(using Context): Tree =
            val tree1 =
                if tree.isInline:
                    # TODO this might not be useful if we do not support #11291
                    val sel1 = typedExpr(tree.selector)(using ctx.addMode(Mode.ForceInline))
                    untpd.cpy.Match(tree)(sel1, tree.cases)
                else: tree

            super.typedMatch(tree1, pt)

        override def typedMatchFinish(tree: untpd.Match, sel: Tree, wideSelType: Type, cases: List[untpd.CaseDef], pt: Type)(using Context) =
            if (not tree.isInline or ctx.owner.isInlineMethod):
                #[ don't reduce match of nested inline method yet ]# super.typedMatchFinish(tree, sel, wideSelType, cases, pt)
            else:
                def selTyped(sel: Tree): Tree =
                    match sel:
                    case Typed(sel2, _): selTyped(sel2)
                    case Block(Nil, sel2) as block: tpd.cpy.Block(block)(Nil, selTyped(sel2))
                    case Inlined(_, Nil, sel2) as inlined:
                        tpd.cpy.Inlined(inlined)(inlined.call, inlined.bindings, selTyped(sel2))
                    case _: sel

                val (retypedSel, selType) =
                    if (sel.isEmpty): (sel, wideSelType)
                    else:
                        val retypedSel = selTyped(sel)
                        (retypedSel, retypedSel.tpe)

                def flattenInlineBlock(tree: Tree): Tree =
                    """ Make an Inlined that has no bindings."""
                    def inlineBlock(call: Tree, stats: List[Tree], expr: Tree): Block =
                        def inlinedTree(tree: Tree) = Inlined(call, Nil, tree).withSpan(tree.span)

                        val stats1 =
                            stats.map:
                                case (stat: ValDef): cpy.ValDef(stat)(rhs = inlinedTree(stat.rhs))
                                case (stat: DefDef): cpy.DefDef(stat)(rhs = inlinedTree(stat.rhs))
                                case stat: inlinedTree(stat)

                        cpy.Block(tree)(stats1, flattenInlineBlock(inlinedTree(expr)))

                    match tree:
                    case Inlined(call, bindings, expr) as tree if not bindings.isEmpty:
                        inlineBlock(call, bindings, expr)
                    case Inlined(call, Nil, Block(stats, expr)) as tree: inlineBlock(call, stats, expr)
                    case _: tree

                def reduceInlineMatchExpr(sel: Tree): Tree =
                    match flattenInlineBlock(sel):
                    case Block(stats, expr): cpy.Block(sel)(stats, reduceInlineMatchExpr(expr))
                    case _:
                        match reduceInlineMatch(sel, selType, cases.asInstanceOf[List[CaseDef]], self):
                        case Some((caseBindings, rhs0)):
                            # drop type ascriptions/casts hiding pattern-bound types (which are now aliases after reducing the match)
                            # note that any actually necessary casts will be reinserted by the typing pass below
                            val rhs1 =
                                match rhs0:
                                case Block(stats, t) if t.span.isSynthetic:
                                    match t:
                                    case Typed(expr, _): Block(stats, expr)
                                    case TypeApply(Select(expr, _) as sel, _) if sel.symbol.isTypeCast: Block(stats, expr)
                                    case _: rhs0
                                case _: rhs0

                            val rhs2 =
                                match rhs1:
                                case Typed(expr, tpt) if rhs1.span.isSynthetic: inlinedConstToLiteral(expr)
                                case _: inlinedConstToLiteral(rhs1)

                            val (usedBindings, rhs3) = dropUnusedDefs(caseBindings, rhs2)
                            val rhs = seq(usedBindings, rhs3)
                            inlining.println:
                                i"--- reduce:\n                                    |{tree}\n                                    |--- to:\n                                    |{rhs}"
                            typedExpr(rhs, pt)
                        case `None`:
                            def guardStr(guard: untpd.Tree) = if (guard.isEmpty): "" else: i" if {guard}"
                            def patStr(cdef: untpd.CaseDef) = i"case {cdef.pat}{guardStr(cdef.guard)}"

                            val msg =
                                if (tree.selector.isEmpty):
                                    em"cannot reduce summonFrom with\n                      | patterns :  {tree.cases.map(patStr).mkString("\n             ")}"
                                else:
                                    em"cannot reduce inline match with\n                        | scrutinee:  {sel} : {selType}\n                        | patterns :  {tree.cases.map(patStr).mkString("\n             ")}"

                            errorTree(tree, msg)

                ctx.handleRecursive("reducing inline match expr", retypedSel, retypedSel):
                    reduceInlineMatchExpr(retypedSel)

        override def newLikeThis(nestingLevel: Int): Typer =
            new InlineTyper(initialErrorCount, nestingLevel)

        override def hasInliningErrors(using Context) = ctx.reporter.errorCount > initialErrorCount
        """ True if this inline typer has already issued errors"""

        private def inlineIfNeeded(tree: Tree, pt: Type, locked: TypeVars)(using Context): Tree =
            ctx.handleRecursive("inlining if needed", tree, tree):
                val meth = tree.symbol
                if meth.isAllOf(DeferredInline):
                    errorTree(tree, em"Deferred inline {meth.showLocated} cannot be invoked")
                else if Inlines.needsInlining(tree):
                    inlinedConstToLiteral(Inlines.inlineCall(simplify(tree, pt, locked)))
                else: tree

        override def typedUnadapted(initTree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
            match super.typedUnadapted(initTree, pt, locked):
            case (member: MemberDef): member.setDefTree
            case tree: tree

        private def specializeEq(tree: Tree): Tree =
            match tree:
            case Apply(Select(arg1, opName) as sel, arg2 :: Nil) if sel.symbol == defn.Any_== or sel.symbol == defn.Any_!= :
                match defn.ScalaValueClasses().find(cls => arg1.tpe.derivesFrom(cls) and arg2.tpe.derivesFrom(cls)):
                case Some(cls):
                    val newOp = cls.requiredMethod(opName, List(cls.typeRef))
                    arg1.select(newOp).withSpan(sel.span).appliedTo(arg2).withSpan(tree.span)
                case `None`: tree
            case _: tree

        override def healAdapt(tree: Tree, pt: Type)(using Context): Tree =
            match (tree, pt):
            #[ Given `(x: T)` with expected type `x.type`, replace the tree with `x`. ]#
            case (Typed(tree1, _), pt: SingletonType) if tree1.tpe <:< pt: tree1
            #[ Cast a skolem based proxy back into a skolem, but only if we need to.
             * E.g. We need to keep the skolem in tests/pos/i26885.scala but expect it widened in tests/pos/i26031.scala.
            ]#
            case (_, sk: SkolemType) if externalParamProxySkolem.get(tree.symbol).contains(sk): tree.cast(sk)
            #[ Same as above, but for nested types (see tests/pos/i26958.scala).
            ]#
            case _ if externalParamProxySkolem.nonEmpty:
                val wtp = tree.tpe.widen

                val substed =
                    new TypeMap:
                        def apply(t: Type): Type =
                            match t:
                            case (t: SkolemType):
                                externalParamProxySkolem.collectFirst:
                                    case (sym, `t`): sym.termRef
                                .getOrElse(t)
                            case _: mapOver(t)
                    .apply(wtp)

                if (substed `ne` wtp) and (substed <:< pt): tree.cast(pt) else: tree
            case _: tree
    end InlineTyper

    private def dropUnusedDefs(bindings: List[MemberDef], tree: Tree)(using Context): (List[MemberDef], Tree) =
        """ Drop any side-effect-free bindings that are unused in expansion or other reachable bindings.
            Inline def bindings that are used only once.
        """
        # inlining.println(i"drop unused $bindings%, % in $tree")
        val (termBindings, typeBindings) = bindings.partition(_.symbol.isTerm)
        if (typeBindings.nonEmpty):
            val typeBindingsSet = SimpleIdentitySet(typeBindings.iterator.map(_.symbol))

            val inlineTypeBindings =
                new TreeTypeMap(typeMap =
                    new TypeMap():
                        override def apply(tp: Type): Type =
                            match tp:
                            case (tr: TypeRef) if tr.prefix.eq(NoPrefix) and typeBindingsSet.contains(tr.symbol):
                                val TypeAlias(res) = (tr.info: @unchecked)
                                res
                            case tp: mapOver(tp)
                , treeMap =
                    case (ident: Ident) if ident.isType and typeBindingsSet.contains(ident.symbol):
                        val TypeAlias(r) = (ident.symbol.info: @unchecked)
                        TypeTree(r).withSpan(ident.span)
                    case tree: tree
                )

            val Block(termBindings1, tree1) = inlineTypeBindings(Block(termBindings, tree))
            dropUnusedDefs(termBindings1.asInstanceOf[List[ValOrDefDef]], tree1)
        else:
            val refCount = MutableSymbolMap[Int]()
            val bindingOfSym = MutableSymbolMap[MemberDef]()

            def isInlineable(binding: MemberDef) =
                match binding:
                case DefDef(_, Nil, _, _) as ddef: isElideableExpr(ddef.rhs)
                case ValDef(_, _, _) as vdef: isElideableExpr(vdef.rhs)
                case _: False

            for binding in bindings:
                if isInlineable(binding):
                    refCount(binding.symbol) := 0
                    bindingOfSym(binding.symbol) := binding
            def updateRefCount(sym: Symbol, inc: Int) = for x in refCount.get(sym): refCount(sym) := x + inc

            def updateTermRefCounts(tree: Tree) =
                tree.typeOpt.foreachPart:
                    case (ref: TermRef): updateRefCount(ref.symbol, 2)  # can't be inlined, so make sure refCount is at least 2
                    case _: ()

            def countRefs(tree: Tree) =
                tree.foreachSubTree:
                    case (t: RefTree):
                        updateRefCount(t.symbol, 1)
                        updateTermRefCounts(t)
                    case ((_: New) | (_: TypeTree)) as t: updateTermRefCounts(t)
                    case _: ()

            countRefs(tree)
            for binding in bindings: countRefs(binding)

            def retain(boundSym: Symbol) =
                refCount.get(boundSym).matchWith:
                    case Some(x): x > 1 or x == 1 and not boundSym.`is`(Method)
                    case none: True
                and not boundSym.`is`(Inline)

            val inlineBindings =
                new TreeMap:
                    override def transform(t: Tree)(using Context) =
                        match t:
                        case (t: RefTree):
                            val sym = t.symbol

                            val t1 =
                                match refCount.get(sym):
                                case Some(1):
                                    match bindingOfSym(sym):
                                    case (binding: ValOrDefDef): integrate(binding.rhs, sym)
                                case none: t

                            super.transform(t1)
                        case (t: (Apply | TypeApply)):
                            val t1 = super.transform(t)
                            if (t1 `eq` t): t else: BetaReduce(t1)
                        case Block(Nil, expr): super.transform(expr)
                        case _: super.transform(t)

            val retained = bindings.filterConserve(binding => retain(binding.symbol))
            if (retained `eq` bindings): (bindings, tree)
            else:
                val expanded = inlineBindings.transform(tree)
                dropUnusedDefs(retained, expanded)

    private def expandMacro(body: Tree, splicePos: SrcPos)(using Context): Tree =
        assert(level == 0)
        val inlinedFrom = enclosingInlineds.last
        val dependencies = macroDependencies(body)(using spliceContext)
        val suspendable = ctx.compilationUnit.isSuspendable
        val printSuspensions = ctx.settings.XprintSuspension.value
        if dependencies.nonEmpty and not ctx.reporter.errorsReported:
            val hints: mutable.ListBuffer[String] | Null =
                if printSuspensions: mutable.ListBuffer.empty[String] else: None

            for sym in dependencies:
                if ctx.compilationUnit.source.file == sym.associatedFile:
                    report.error(em"Cannot call macro {sym} defined in the same source file", call.srcPos)
                else if ctx.settings.YnoSuspendedUnits.value:
                    val addendum = ", suspension prevented by -Yno-suspended-units"
                    report.error(em"Cannot call macro {sym} defined in the same compilation run{addendum}", call.srcPos)
                if suspendable and printSuspensions:
                    hints.nn += i"suspension triggered by macro call to {sym.showLocated} in {sym.associatedFile}"
            if suspendable:
                if ctx.settings.YnoSuspendedUnits.value:
                    return:
                        errorTree(
                            ref(defn.Predef_undefined).withSpan(splicePos.span),
                            em"could not expand macro, suspended units are disabled by -Yno-suspended-units",
                            splicePos,
                        )
                else: ctx.compilationUnit.suspend(hints.nn.toList.mkString(", "))
            # this throws a SuspendException

        val evaluatedSplice =
            inContext(quoted.MacroExpansion.context(inlinedFrom)):
                Splicer.splice(body, splicePos, inlinedFrom.srcPos, MacroClassLoader.fromContext)

        val inlinedNormalizer =
            new TreeMap:
                override def transform(tree: tpd.Tree)(using Context): tpd.Tree =
                    match tree:
                    case Inlined(_, Nil, expr) as tree if tree.inlinedFromOuterScope and enclosingInlineds.isEmpty:
                        transform(expr)
                    case _: super.transform(tree)

        val normalizedSplice = inlinedNormalizer.transform(evaluatedSplice)
        if (normalizedSplice.isEmpty): normalizedSplice else: normalizedSplice.withSpan(splicePos.span)

    private def macroDependencies(tree: Tree)(using Context) =
        """ Return the set of symbols that are referred at level -1 by the tree and defined in the current run.
            This corresponds to the symbols that will need to be interpreted.
        """
        new TreeAccumulator[List[Symbol]]:
            override def apply(syms: List[Symbol], tree: tpd.Tree)(using Context): List[Symbol] =
                match tree:
                case Closure(env, meth, tpt) if meth.symbol.isAnonymousFunction: self(syms, tpt :: env)
                case (tree: RefTree) if tree.isTerm and level == -1 and tree.symbol.isDefinedInCurrentRun and not tree.symbol.isLocal:
                    foldOver(tree.symbol :: syms, tree)
                case (_: This) if level == -1 and tree.symbol.isDefinedInCurrentRun: tree.symbol :: syms
                case (_: TypTree): syms
                case _: foldOver(syms, tree)
        .apply(Nil, tree)
end Inliner
