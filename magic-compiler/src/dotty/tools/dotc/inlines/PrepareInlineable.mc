# package dotty.tools
# package dotc
# package inlines
from .dotty.tools.dotc.ast import Trees, tpd, untpd
from .Trees import *
from .core import *
from .Flags import *
from .Symbols import *
from .Flags import *
from .Types import *
from .Decorators import *
from .StdNames import nme
from .Contexts import *
from .Names import Name, TermName
from .NameKinds import InlineAccessorName, UniqueInlineName
from .inlines import Inlines
from .NameOps import *
from .Annotations import *
from .transform import AccessProxies, Splicer
from .staging import CrossStageSafety
from .config.Printers import inlining
from .util import Property
from .staging import StagingLevel
from .dotty.tools.dotc.reporting import Message
from .dotty.tools.dotc.util import SrcPos

object PrepareInlineable:
    from .tpd import *
    private val InlineAccessorsKey = new Property.Key[InlineAccessors]

    def initContext(ctx: Context): Context =
        ctx.fresh.setProperty(InlineAccessorsKey, new InlineAccessors)

    def makeInlineable(tree: Tree)(using Context): Tree =
        ctx.property(InlineAccessorsKey).get.makeInlineable(tree)

    def addAccessorDefs(cls: Symbol, body: List[Tree])(using Context): List[Tree] =
        match ctx.property(InlineAccessorsKey):
        case Some(inlineAccessors): inlineAccessors.addAccessorDefs(cls, body)
        case _: body

    open class InlineAccessors extends AccessProxies:
        override open def passReceiverAsArg(name: Name)(using Context): Boolean =
            """ If an inline accessor name wraps a unique inline name, this is taken as indication
                that the inline accessor takes its receiver as first parameter. Such accessors
                are created by MakeInlineablePassing.
            """
            match name:
            case InlineAccessorName(UniqueInlineName(_, _)): True
            case _: False

        abstract class MakeInlineableMap(open val inlineSym: Symbol) extends TreeMap, Insert:
            """ A tree map which inserts accessors for non-public term members accessed from inlined code."""
            open def accessorNameOf(name: TermName, site: Symbol)(using Context): TermName =
                accName = InlineAccessorName(name)
                if site.isExtensibleClass: accName.expandedName(site) else: accName

            open def needsAccessor(refTree: RefTree | TypeApply | Apply)(using Context): Boolean =
                """ A definition needs an accessor if it is private, protected, or qualified private
                    and it is not part of the tree that gets inlined. The latter test is implemented
                    by excluding all symbols properly contained in the inline method.

                    Protected definitions do not need an accessor if they refer to symbols
                    inherited by a class defined inside of the inline method.

                    Constant vals don't need accessors since they are inlined in FirstTransform.
                    Inline methods don't need accessors since they are inlined in Typer.

                    When creating accessors for staged/quoted code we only need to create accessors
                    for the code that is staged. This excludes code at level 0 (except if it is inlined).
                """
                def referencesInlineContainedClassDef(tree: Tree): Boolean =
                    match tree:
                    case Apply(qual, _): referencesInlineContainedClassDef(qual)
                    case TypeApply(qual, _): referencesInlineContainedClassDef(qual)
                    case Select(qual, _): qual.tpe.isInstanceOf[ThisType] and qual.symbol.isContainedIn(inlineSym)
                    case _: False

                sym = refTree.symbol
                sym.isTerm and (sym.isOneOf(AccessFlags) or sym.privateWithin.exists) and not sym.isContainedIn(inlineSym) and not sym.hasPublicInBinary and not (sym.`is`(Protected) and referencesInlineContainedClassDef(refTree)) and not (sym.isStableMember and sym.info.widenTermRefExpr.isInstanceOf[ConstantType]) and not sym.isInlineMethod
                and (Inlines.inInlineMethod or StagingLevel.level > 0)

            def preTransform(tree: Tree)(using Context): Tree

            open def postTransform(tree: Tree)(using Context): Tree =
                match tree:
                case Assign(lhs, rhs) if lhs.symbol.name.`is`(InlineAccessorName):
                    cpy.Apply(tree)(useSetter(lhs), rhs :: Nil)
                case _: tree

            override open def transform(tree: Tree)(using Context): Tree =
                postTransform(super.transform(preTransform(tree)))

            #[protected]# open def checkUnstableAccessor(accessedTree: Tree, accessor: Symbol)(using Context): Unit =
                if ctx.settings.Whas.unstableInlineAccessors:
                    accessorTree = accessorDef(accessor, accessedTree.symbol)
                    report.warning(
                        reporting.messages.UnstableInlineAccessor(accessedTree.symbol, accessorTree),
                        accessedTree
                    )

        open class MakeInlineableDirect(inlineSym: Symbol) extends MakeInlineableMap(inlineSym):
            """ Direct approach: place the accessor with the accessed symbol. This has the
                advantage that we can re-use the receiver as is. But it is only
                possible if the receiver is essentially this or an outer this, which is indicated
                by the test that we can find a host for the accessor.
            """
            open def preTransform(tree: Tree)(using Context): Tree =
                match tree:
                case (tree: RefTree) if needsAccessor(tree):
                    if (tree.symbol.isConstructor):
                        report.error("Private constructors used in inline methods require @publicInBinary", tree.srcPos)
                        tree
                    else:
                        accessor = useAccessor(tree)
                        if tree != accessor:
                            checkUnstableAccessor(tree, accessor.symbol)
                            # Keep the member's path-dependent type (e.g. `ctx.T`). The receiver of a private inline
                            # method is always typed as its owner class (see the upcast in Inliner), so the path is valid.
                            if inlineSym.`is`(Private) and tree.symbol.isStableMember and not tree.symbol.`is`(Method):
                                accessor.ensureConforms(tree.tpe)
                            else: accessor
                        else: accessor
                case _: tree

            override open def ifNoHost(reference: RefTree)(using Context): Tree = reference

        open class MakeInlineablePassing(inlineSym: Symbol) extends MakeInlineableMap(inlineSym):
            """ Fallback approach if the direct approach does not work: Place the accessor method
                in the same class as the inline method, and let it take the receiver as parameter.
                This is tricky, since we have to find a suitable type for the parameter, which might
                require additional type parameters for the inline accessor. An example is in the
                `TestPassing` class in test `run/inline/inlines_1`:

                ```
                  class C[T](x: T) {
                    private[inlines] def next[U](y: U): (T, U) = (x, y)
                  }
                  class TestPassing {
                    inline def foo[A](x: A): (A, Int) = {
                    val c = new C[A](x)
                    c.next(1)
                  }
                  inline def bar[A](x: A): (A, String) = {
                    val c = new C[A](x)
                    c.next("")
                  }
                ```

                `C` could be compiled separately, so we cannot place the inline accessor in it.
                Instead, the inline accessor goes into `TestPassing` and takes the actual receiver
                type as argument:

                ```
                  def inline$next$i1[A, U](x$0: C[A])(y: U): (A, U) =
                    x$0.next[U](y)
                ```

                Since different calls might have different receiver types, we need to generate one
                such accessor per call, so they need to have unique names.
            """
            open def preTransform(tree: Tree)(using Context): Tree =
                match tree:
                case (tree: (Apply | TypeApply | RefTree)) if needsAccessor(tree) and tree.isTerm and not tree.symbol.isConstructor:
                    refPart = funPart(tree)
                    argss = allArgss(tree)
                    qual = qualifier(refPart)
                    inlining.println:
                        i"adding receiver passing inline accessor for {tree}/{refPart} -> ({qual.tpe}, {refPart}: {refPart.getClass}, {argss}%, %"

                    # Need to dealias in order to catch all possible references to abstracted over types in
                    # substitutions
                    dealiasMap =
                        new TypeMap:
                            def apply(t: Type) = mapOver(t.dealias)

                    qualType = dealiasMap(qual.tpe.widen)

                    # The types that are local to the inline method, and that therefore have
                    # to be abstracted out in the accessor, which is external to the inline method
                    localRefs =
                        qualType.namedPartsWith(ref => ref.isType and ref.symbol.isContainedIn(inlineSym)).toList

                    # Add qualifier type as leading method argument to argument `tp`
                    def addQualType(tp: Type): Type =
                        match tp:
                        case (tp: PolyType): tp.derivedLambdaType(tp.paramNames, tp.paramInfos, addQualType(tp.resultType))
                        case (tp: ExprType): addQualType(tp.resultType)
                        case tp if qualType.typeSymbol.`is`(Package): MethodType(Nil, tp)
                        case tp: MethodType(qualType.simplified :: Nil, tp)

                    # Abstract accessed type over local refs
                    def abstractQualType(mtpe: Type): Type =
                        if (localRefs.isEmpty): mtpe
                        else: PolyType.fromParams(localRefs.map(_.symbol.asType), mtpe).asInstanceOf[PolyType].flatten

                    accessed = refPart.symbol.asTerm
                    accessedType = refPart.tpe.widen

                    accessor =
                        accessorSymbol(
                            owner = inlineSym.owner,
                            accessorName = InlineAccessorName(UniqueInlineName.fresh(accessed.name)),
                            accessorInfo = abstractQualType(addQualType(dealiasMap(accessedType))),
                            accessed = accessed
                        )

                    checkUnstableAccessor(tree, accessor)
                    val (leadingTypeArgs, otherArgss) = splitArgs(argss)

                    argss1 =
                        joinArgs(
                            localRefs.map(TypeTree(_)) ++ leadingTypeArgs,
                            #[ TODO: pass type parameters in two sections? ]# if qualType.typeSymbol.`is`(Package): Nil :: otherArgss else: (qual :: Nil) :: otherArgss
                        )

                    ref(accessor).appliedToArgss(argss1).withSpan(tree.span)
                # TODO: Handle references to non-public types.
                # This is quite tricky, as such types can appear anywhere, including as parts
                # of types of other things. For the moment we do nothing and complain
                # at the implicit expansion site if there's a reference to an inaccessible type.
                # Draft code (incomplete):
                #
                #  val accessor = accessorSymbol(tree, TypeAlias(tree.tpe)).asType
                #  myAccessors += TypeDef(accessor).withPos(tree.pos.focus)
                #  ref(accessor).withSpan(tree.span)
                #
                case (_: TypeDef) if tree.symbol.`is`(Case):
                    report.error(reporting.messages.CaseClassInInlinedCode(tree), tree)
                    tree
                case _: tree

        open def makeInlineable(tree: Tree)(using Context): Tree =
            """ Adds accessors for all non-public term members accessed
                from `tree`. Non-public type members are currently left as they are.
                This means that references to a private type will lead to typing failures
                on the code when it is inlined. Less than ideal, but hard to do better (see below).

                @return If there are accessors generated, a thicket consisting of the rewritten `tree`
                        and all accessors, otherwise the original tree.
            """
            inlineSym = ctx.owner
            if (inlineSym.owner.isTerm):
                # Inlineable methods in local scopes can only be called in the scope they are defined,
                # so no accessors are needed for them.
                tree
            else:
                new MakeInlineablePassing(inlineSym).transform(new MakeInlineableDirect(inlineSym).transform(tree))

    def isLocalOrParam(sym: Symbol, inlineMethod: Symbol)(using Context): Boolean =
        sym.isContainedIn(inlineMethod) and sym != inlineMethod

    def isLocal(sym: Symbol, inlineMethod: Symbol)(using Context): Boolean =
        isLocalOrParam(sym, inlineMethod) and not (sym.`is`(Param) and sym.owner == inlineMethod)

    def wrapRHS(original: untpd.DefDef, tpt: Tree, rhs: Tree)(using Context): Tree =
        """ The type ascription `rhs: tpt`, unless `original` is `transparent`."""
        isInferred =
            match tpt:
            case (tpt: TypeTree): tpt.isInferred
            case _: False

        if original.mods.`is`(Transparent): rhs
        else: Typed(rhs, TypeTree(tpt.tpe, inferred = isInferred).withSpan(tpt.span))

    def dropInlineIfError(sym: Symbol, op: => Tree)(using Context): Tree =
        """ Return result of evaluating `op`, but drop `Inline` flag and `Body` annotation
            of `sym` in case that leads to errors.
        """
        initialErrorCount = ctx.reporter.errorCount
        try: op
        finally:
            if ctx.reporter.errorCount != initialErrorCount:
                sym.resetFlag(Inline)
                sym.resetFlag(Transparent)
                sym.removeAnnotation(defn.BodyAnnot)

    def registerInlineInfo(inlined: Symbol, treeExpr: Context ?=> Tree)(using Context): Unit =
        """ Register inline info for given inlineable method `sym`.

            @param inlined     The symbol denotation of the inlineable method for which info is registered
            @param treeExpr    A function that computes the tree to be inlined, given a context
                               This tree may still refer to non-public members.
            @param ctx         The context to use for evaluating `treeExpr`. It needs
                               to have the inline method as owner.
        """
        match inlined.unforcedAnnotation(defn.BodyAnnot):
        case Some(ann: ConcreteBodyAnnotation): ()
        case Some(ann: LazyBodyAnnotation) if ann.isEvaluated or ann.isEvaluating: ()
        case _:
            if (not ctx.isAfterTyper):
                inlineCtx = ctx
                inlined.updateAnnotation:
                    LazyBodyAnnotation:
                        witness val ctx: Context = inlineCtx
                        var inlinedBody := dropInlineIfError(inlined, treeExpr)
                        if inlined.isInlineMethod:
                            inlinedBody :=
                                dropInlineIfError(
                                    inlined,
                                    checkInlineMethod(inlined, PrepareInlineable.makeInlineable(inlinedBody))
                                )
                        inlining.println(i"Body to inline for {inlined}: {inlinedBody}")
                        inlinedBody

    private def checkInlineMethod(inlined: Symbol, body: Tree)(using Context): {body} =
        if Inlines.inInlineMethod(using ctx.outer):
            report.error(
                em"Implementation restriction: nested inline methods are not supported",
                inlined.srcPos
            )
        if (inlined.`is`(Macro) and not ctx.isAfterTyper):
            def checkMacro(tree: Tree): Unit =
                match tree:
                case Splice(code):
                    if (code.symbol.flags.`is`(Inline)):
                        report.error("Macro cannot be implemented with an `inline` method", code.srcPos)
                    Splicer.checkValidMacroBody(code)
                    (new CrossStageSafety).transform(body)  # Ignore output, only check cross-stage safety
                case Block(List(stat), Literal(Constants.Constant(()))): checkMacro(stat)
                case Block(Nil, expr): checkMacro(expr)
                case Typed(expr, _): checkMacro(expr)
                case Block(DefDef(nme.ANON_FUN, _, _, _) :: Nil, Closure(_, fn, _)) if fn.symbol.info.isImplicitMethod:
                    # TODO Support this pattern
                    report.error(
                        "Macros using a return type of the form `foo(): X ?=> Y` are not yet supported.\n              |\n              |Place the implicit as an argument (`foo()(using X): Y`) to overcome this limitation.\n              |".stripMargin,
                        tree.srcPos
                    )
                case _:
                    report.error(
                        "Malformed macro.\n              |\n              |Expected the splice ${...} to be at the top of the RHS:\n              |  inline def foo(inline x: X, ..., y: Y): Int = ${ impl('x, ... 'y) }\n              |\n              | * The contents of the splice must call a static method\n              | * All arguments must be quoted\n            ".stripMargin,
                        inlined.srcPos
                    )

            checkMacro(body)
        body
