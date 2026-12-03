# package dotty.tools
# package dotc
# package transform
from .MegaPhase import *
from .ast.tpd import *
from .core.DenotTransformers import *
from .core.Symbols import *
from .core.Contexts import *
from .core.Phases import *
from .core.Types import *
from .core.Flags import *
from .core.Decorators import *
from .core.StdNames import nme
from .core.Names import *
from .core.NameOps import *
from .core.NameKinds import SuperArgName
from .inlines import Inlines
from scala.annotation import tailrec
from scala.collection import mutable

open class ExplicitOuter extends MiniPhase, InfoTransformer:
    """ This phase adds outer accessors to classes and traits that need them.
        Compared to Scala 2.x, it tries to minimize the set of classes
        that take outer accessors by scanning class implementations for
        outer references.

        The following things are delayed until erasure and are performed
        by class OuterOps:

         - add outer parameters to constructors
         - pass outer arguments in constructor calls

         replacement of outer this by outer paths is done in Erasure.
         needs to run after pattern matcher as it can add outer checks and force creation of `$outer`.
    """
    private val thisPhase: {self} = self
    from .ExplicitOuter import *
    override open def phaseName: String = ExplicitOuter.name
    override open def description: String = ExplicitOuter.description
    override open def runsAfter: Set[String] = Set(HoistSuperArgs.name)
    override open def runsAfterGroupsOf: Set[String] = Set(PatternMatcher.name)
    override open def changesMembers: Boolean = True  # the phase adds outer accessors

    override open def transformInfo(tp: Type, sym: Symbol)(using Context): Type =
        """ Add outer accessors if a class always needs an outer pointer"""
        match tp:
        case ClassInfo(_, cls, _, decls, _) as tp if needsOuterAlways(cls):
            newDecls = decls.cloneScope
            newOuterAccessors(cls).foreach(newDecls.enter)
            tp.derivedClassInfo(decls = newDecls)
        case _: tp

    override open def infoMayChange(sym: Symbol)(using Context): Boolean =
        sym.isClass and not sym.`is`(JavaDefined)

    override open def transformTemplate(impl: Template)(using Context): Tree =
        """ First, add outer accessors if a class does not have them yet and it references an outer this.
            If the class has outer accessors, implement them.
            Furthermore, if a parent trait might have an outer accessor,
            provide an implementation for the outer accessor by computing the parent's
            outer from the parent type prefix. If the trait ends up not having an outer accessor
            after all, the implementation is redundant, but does no harm.
            The same logic is not done for non-trait parent classes because for them the outer
            pointer is passed in the super constructor, which will be implemented later in
            a separate phase which needs to run after erasure. However, we make sure here
            that the super class constructor is indeed a New, and not just a type.
        """
        cls = ctx.owner.asClass
        isTrait = cls.`is`(Trait)
        if needsOuterIfReferenced(cls) and not needsOuterAlways(cls) and referencesOuter(cls, impl):
            ensureOuterAccessors(cls)
        clsHasOuter = hasOuter(cls)
        if (clsHasOuter or cls.mixins.exists(needsOuterIfReferenced)):
            newDefs = new mutable.ListBuffer[Tree]
            if (clsHasOuter):
                if (isTrait): newDefs += DefDef(outerAccessor(cls).asTerm, EmptyTree)
                else:
                    outerParamAcc = outerParamAccessor(cls)
                    newDefs += ValDef(outerParamAcc, EmptyTree)
                    newDefs += DefDef(outerAccessor(cls).asTerm, ref(outerParamAcc))
            for parentTrait in cls.mixins:
                if (needsOuterIfReferenced(parentTrait)):
                    parentTp = cls.denot.thisType.baseType(parentTrait)
                    outerAccImpl = newOuterAccessor(cls, parentTrait).enteredAfter(thisPhase)
                    newDefs += DefDef(outerAccImpl, singleton(fixThis(outerPrefix(parentTp))))

            parents1 =
                impl.parents.traverse: parent =>
                    yield:
                        parentCls = parent.tpe.classSymbol.asClass
                        match parent:
                        # if we are in a regular class and first parent is also a regular class,
                        # make sure we have a constructor
                        case (parent: TypeTree) if not cls.`is`(Trait) and not parentCls.`is`(Trait) and not defn.NotRuntimeClasses.contains(parentCls):
                            New(parent.tpe, Nil).withSpan(impl.span)
                        case _: parent

            cpy.Template(impl)(parents = parents1, body = impl.body ++ newDefs)
        else: impl

    override open def transformClosure(tree: Closure)(using Context): Tree =
        if (tree.tpt `ne` EmptyTree):
            cls = tree.tpt.asInstanceOf[TypeTree].tpe.classSymbol
            if (cls.exists and hasOuter(cls.asClass)):
                report.error("Not a single abstract method type, requires an outer pointer", tree.srcPos)
        tree

object ExplicitOuter:
    val name: String = "explicitOuter"
    val description: String = "add accessors to outer classes from nested ones"

    def ensureOuterAccessors(cls: ClassSymbol)(using Context): Unit =
        """ Ensure that class `cls` has outer accessors"""
        atPhase(explicitOuterPhase.next):
            if (not hasOuter(cls)):
                newOuterAccessors(cls).foreach(_.enteredAfter(explicitOuterPhase.asInstanceOf[DenotTransformer]))

    private def newOuterAccessors(cls: ClassSymbol)(using Context) =
        """ The outer accessor and potentially outer param accessor needed for class `cls`"""
        newOuterAccessor(cls, cls) :: (if (cls.`is`(Trait)): Nil else: newOuterParamAccessor(cls) :: Nil)

    private def outerClass(cls: ClassSymbol)(using Context): Symbol =
        """ Scala 2.x and Dotty don't always agree on what should be the type of the outer parameter,
            so we replicate the old behavior when passing arguments to methods coming from Scala 2.x.
        """
        encl = cls.owner.enclosingClass
        if (cls.`is`(Scala2x)):
            match encl.asClass.classInfo.selfInfo:
            case (tp: TypeRef): tp.classSymbol
            case (_self_ : Symbol): _self_
            case _: encl
        else: encl

    private def newOuterSym(owner: ClassSymbol, cls: ClassSymbol, name: TermName, flags: FlagSet)(using Context) =
        """ A new outer accessor or param accessor.
            @param  owner  The class where the outer accessor is located
            @param  cls    The class relative to which the outer is computed (can be a base class of owner)
            @param  name   The name of the outer access
            @param  flags  The flags of the outer accessor

           The type of the outer accessor is computed as follows:
           Let O[X1, .., Xn] be the class enclosing `cls`.
            - if owner == cls, O[X1, ..., Xn]
            - otherwise, if the class P enclosing `owner` derives from O, the
              base type of P.this wrt class O
            - otherwise O[?, ..., ?]
        """
        outerThis = owner.owner.enclosingClass.thisType
        outerCls = outerClass(cls)
        prefix = owner.thisType.baseType(cls).normalizedPrefix

        target =
            if (owner == cls): outerCls.appliedRef
            else:
                outerThis.baseType(outerCls).orElse:
                    if prefix == NoPrefix: outerCls.typeRef.appliedTo(outerCls.typeParams.map(_ => TypeBounds.empty))
                    else: prefix.widen

        info = if (flags.`is`(Method)): ExprType(target) else: target
        currentNestingLevel = ctx.nestingLevel
        atPhaseNoEarlier(explicitOuterPhase.next):
            #[ outer accessors are entered at explicitOuter + 1, should not be defined before. ]# newSymbol(
                owner,
                name,
                SyntheticArtifact | flags,
                info,
                coord = cls.coord,
                nestingLevel = currentNestingLevel
            )

    private def newOuterParamAccessor(cls: ClassSymbol)(using Context) =
        """ A new param accessor for the outer field in class `cls`"""
        newOuterSym(cls, cls, nme.OUTER, LocalParamAccessor)

    private def newOuterAccessor(owner: ClassSymbol, cls: ClassSymbol)(using Context) =
        """ A new outer accessor for class `cls` which is a member of `owner`"""
        deferredIfTrait = if (owner.`is`(Trait)): Deferred else: EmptyFlags
        outerAccIfOwn = if (owner == cls): OuterAccessor else: EmptyFlags
        newOuterSym(owner, cls, outerAccName(cls), Final | StableMethod | outerAccIfOwn | deferredIfTrait)

    private def outerAccName(cls: ClassSymbol)(using Context): TermName = nme.OUTER.expandedName(cls)

    private def outerOwner(sym: Symbol)(using Context): Symbol =
        owner = sym.effectiveOwner
        if owner.name.`is`(SuperArgName) or owner.isLocalDummy: owner.enclosingClass else: owner

    def needsOuterIfReferenced(cls: ClassSymbol)(using Context): Boolean =
        """ Class needs an outer pointer, provided there is a reference to an outer this in it."""
        not (cls.isStatic or outerOwner(cls).isStaticOwner or cls.`is`(PureInterface))

    private def needsOuterAlways(cls: ClassSymbol)(using Context): Boolean =  # needs outer because we might not know whether outer is referenced or not  # needs outer for parent traits  # needs outer to be reachable from inlined references in other units
        """ Class unconditionally needs an outer pointer. This is the case if
            the class needs an outer pointer if referenced and one of the following holds:
            - we might not know at all instantiation sites whether outer is referenced or not
            - we need to potentially pass along outer to a parent class or trait
            - it is a module whose inline members reference its outer (see below)
        """
        needsOuterIfReferenced(cls)
        and (not hasOnlyLocalInstantiation(cls) or cls.mixins.exists(needsOuterIfReferenced) or cls.info.parents.exists(parent => #[ needs outer to potentially pass along to parent ]# needsOuterIfReferenced(parent.classSymbol.asClass) or referencesOuterViaInlineMembers(cls)))

    private def hasOnlyLocalInstantiation(cls: ClassSymbol)(using Context): Boolean =
        """ Class is only instantiated in the compilation unit where it is defined"""
        # Modules are normally locally instantiated, except if they are declared in a trait,
        # in which case they will be instantiated in the classes that mix in the trait.
        if cls.`is`(Module): not cls.owner.`is`(Trait) else: cls.isLocalToCompilationUnit

    private def referencesOuterViaInlineMembers(cls: ClassSymbol)(using Context): Boolean =
        """ Does a module `cls` have an inline member whose body references its outer this?

            Inline method bodies can be expanded in downstream units.
            If that body needs an access to outer, the module's outer
            accessor must be reconstructed in the downstream unit as well.
        """
        cls.`is`(Module) and cls.info.decls.toList.exists(mbr =>
            mbr.isInlineMethod and Inlines.hasBodyToInline(mbr)
            and referencesOuter(cls, Inlines.bodyToInline(mbr))
        )

    private def outerParamAccessor(cls: ClassSymbol)(using Context): TermSymbol =
        """ The outer parameter accessor of cass `cls`"""
        outer = cls.info.decl(nme.OUTER).symbol
        assert(outer.isTerm, i"missing outer accessor in {cls}")
        outer.asTerm

    def outerAccessor(cls: ClassSymbol)(using Context): Symbol =  # fast return to avoid scanning package decls
        """ The outer accessor of class `cls`. To find it is a bit tricky. The
            class might have been moved with new owners between ExplicitOuter and Erasure,
            where the method is also called. For instance, it might have been part
            of a by-name argument, and therefore be moved under a closure method
            by ElimByName. In that case looking up the method again at Erasure with the
            fully qualified name `outerAccName` will fail, because the `outerAccName`'s
            result is phase dependent. In that case we use a backup strategy where we search all
            definitions in the class to find the one with the OuterAccessor flag.
        """
        if (cls.isStatic): NoSymbol
        else:
            cls.info.member(outerAccName(cls)).suchThat(_.`is`(OuterAccessor)).symbol `orElse` cls.info.decls.find(_.`is`(OuterAccessor))

    private def hasOuter(cls: ClassSymbol)(using Context): Boolean =
        """ Class has an outer accessor. Can be called only after phase ExplicitOuter."""
        needsOuterIfReferenced(cls) and outerAccessor(cls).exists

    def needsOuterParam(cls: ClassSymbol)(using Context): Boolean =
        """ Class constructor needs an outer argument. Can be called only after phase ExplicitOuter."""
        not cls.`is`(Trait) and needsOuterIfReferenced(cls)
        and (cls.`is`(JavaDefined) or #[ java inner class doesn't has outer accessor ]# outerAccessor(cls).exists)

    def referencesOuter(cls: Symbol, tree: Tree)(using Context): Boolean =
        """ Tree references an outer class of `cls` which is not a static owner."""
        test =
            new TreeAccumulator[Boolean]:
                private var inInline := False
                def isOuterSym(sym: Symbol) = not sym.isStaticOwner and cls.isProperlyContainedIn(sym)

                def isOuterRef(ref: Type): Boolean =
                    match ref:
                    case (ref: ThisType): isOuterSym(ref.cls)
                    # ref.symbol will be placed in enclosing class scope by LambdaLift, so it might need
                    # an outer path then.

                    # If not hoistable, ref.symbol will get a proxy in immediately enclosing class. If this properly
                    # contains the current class, it needs an outer path.
                    # If the symbol is hoistable, it might have free variables for which the same
                    # reasoning applies. See pos/i1664.scala
                    case (ref: TermRef):
                        if (ref.prefix `ne` NoPrefix): not ref.symbol.isStatic and isOuterRef(ref.prefix)
                        else:
                            ref.symbol.isOneOf(HoistableFlags) and isOuterSym(ref.symbol.owner.enclosingClass)
                            or ctx.owner.enclosingClass.owner.enclosingClass.isContainedIn(ref.symbol.owner)
                    case _: False

                def hasOuterPrefix(tp: Type): Boolean =
                    match tp.stripped:
                    case AppliedType(tycon, _): hasOuterPrefix(tycon)
                    case TypeRef(prefix, _): isOuterRef(prefix)
                    case _: False

                def containsOuterRefsAtTopLevel(tp: Type): Boolean =
                    match tp:
                    case (tp: SingletonType): isOuterRef(tp)
                    case (tp: AndOrType): containsOuterRefsAtTopLevel(tp.tp1) or containsOuterRefsAtTopLevel(tp.tp2)
                    case _: False

                def containsOuterRefsAnywhere(tp: Type): Boolean =
                    def hasOuterRef(t: Type) =
                        t.matchWith:
                            case (t: SingletonType): isOuterRef(t)
                            case _: False
                        or:
                            t1 = t.dealias
                            (t1 `ne` t) and containsOuterRefsAnywhere(t1)

                    tp.existsPart(hasOuterRef, StopAt.Static)

                def containsOuterRefs(t: Tree): Boolean =
                    match t:
                    case (_: This) | (_: Ident): isOuterRef(t.tpe)
                    case (nw: New):
                        newType = nw.tpe.dealias
                        newCls = newType.classSymbol
                        isOuterSym(newCls.owner.enclosingClass) or hasOuterPrefix(newType)
                        or newCls.owner.isTerm and cls.isProperlyContainedIn(newCls)
                    # newCls might get proxies for free variables. If current class is
                    # properly contained in newCls, it needs an outer path to newCls access the
                    # proxies and forward them to the new instance.
                    case (app: TypeApply) if app.symbol.isTypeTest:
                        # Type tests of singletons translate to `eq` tests with references, which might require outer pointers
                        containsOuterRefsAtTopLevel(app.args.head.tpe.dealias)
                    case (t: TypeTree) if inInline:
                        # Expansions of inline methods must be able to address outer types
                        containsOuterRefsAnywhere(t.tpe)
                    case _: False

                def apply(x: Boolean, t: Tree)(using Context) =
                    if x or containsOuterRefs(t): True
                    else:
                        match t:
                        case (t: DefDef) if t.symbol.isInlineMethod:
                            saved = inInline
                            inInline := True
                            try: foldOver(x, t)
                            finally: inInline := saved
                        case _: foldOver(x, t)

        test(False, tree)
    end referencesOuter

    private inline val HoistableFlags = Method | Lazy | Module

    private def outerPrefix(tpe: Type)(using Context): Type =
        """ The outer prefix implied by type `tpe`"""
        match tpe:
        case (tpe: TypeRef) if tpe.symbol.isClass:
            if tpe.prefix `eq` NoPrefix: tpe.symbol.owner.enclosingClass.thisType else: tpe.prefix
        case (tpe: TypeProxy): atPhaseNoLater(erasurePhase)(outerPrefix(tpe.superType))

    private def fixThis(tpe: Type)(using Context): Type =
        """ It's possible (i1755.scala gives an example) that the type
            given by outerPrefix contains a This-reference to a module outside
            the context where that module is defined. This needs to be translated
            to an access to the module object from the enclosing class or object.

            This solution is a bit of a hack; it would be better to avoid
            such references to the This of a module from outside the module
            in the first place. I was not yet able to find out how such references
            arise and how to avoid them.
        """
        match tpe:
        case (tpe: ThisType) if tpe.cls.`is`(Module) and not ctx.owner.isContainedIn(tpe.cls):
            fixThis(tpe.cls.owner.thisType.select(tpe.cls.sourceModule.asTerm))
        case (tpe: TermRef): tpe.derivedSelect(fixThis(tpe.prefix))
        case _: tpe

    extension (sym: Symbol) def isOuterParamAccessor(using Context): Boolean = sym.`is`(ParamAccessor) and sym.name == nme.OUTER
    def outer(using Context): OuterOps = new OuterOps(ctx)

    open class OuterOps(open val ictx: Context) extends AnyVal:
        """ The operations in this class
             - add outer parameters
             - pass outer arguments to these parameters
             - replace outer this references by outer paths.
            They are called from erasure. There are two constraints which
            suggest these operations should be done in erasure.
             - Replacing this references with outer paths loses aliasing information,
               so programs will not typecheck with unerased types unless a lot of type
               refinements are added. Therefore, outer paths should be computed no
               earlier than erasure.
             - outer parameters should not show up in signatures, so again
               they cannot be added before erasure.
             - outer arguments need access to outer parameters as well as to the
               original type prefixes of types in New expressions. These prefixes
               get erased during erasure. Therefore, outer arguments have to be passed
               no later than erasure.
        """
        witness def given_Context[Dummy]: Context = ictx
        """ The context of all operations of this class"""

        open def addParam(cls: ClassSymbol, tp: Type): Type =
            """ If `cls` has an outer parameter add one to the method type `tp`."""
            if (needsOuterParam(cls)):
                val MethodTpe(pnames, ptypes, restpe) as mt = (tp: @unchecked)
                mt.derivedLambdaType(nme.OUTER :: pnames, outerClass(cls).typeRef :: ptypes, restpe)
            else: tp

        open def args(fun: Tree): List[Tree] =
            """ If function in an apply node is a constructor that needs to be passed an
                outer argument, the singleton list with the argument, otherwise Nil.
            """
            if (fun.symbol.isConstructor):
                cls = fun.symbol.owner.asClass

                def outerArg(receiver: Tree): Tree =
                    match receiver:
                    case New(_) | Super(_, _): singleton(fixThis(outerPrefix(receiver.tpe)))
                    case This(_): ref(outerParamAccessor(cls))  # will be rewired to outer argument of secondary constructor in phase Constructors
                    case TypeApply(Select(r, nme.asInstanceOf_), args): outerArg(r)  # cast was inserted, skip

                if (needsOuterParam(cls)):
                    match methPart(fun):
                    case Select(receiver, _): outerArg(receiver).withSpan(fun.span) :: Nil
                else: Nil
            else: Nil

        open def argsForNew(cls: ClassSymbol, tpe: Type): List[Tree] =
            """ If the constructors of the given `cls` need to be passed an outer
                argument, the singleton list with the argument, otherwise Nil.
            """
            if (needsOuterParam(cls)): singleton(fixThis(outerPrefix(tpe))) :: Nil else: Nil

        open def path(start: Tree = This(ctx.owner.lexicallyEnclosingClass.asClass), toCls: Symbol = NoSymbol, count: Int = -1): Tree =
            """ A path of outer accessors starting from node `start`. `start` defaults to the
                context owner's this node. There are two alternative conditions that determine
                where the path ends:

                 - if the initial `count` parameter is non-negative: where the number of
                   outer accessors reaches count.
                 - if the initial `count` parameter is negative: where the class symbol of
                   the type of the reached tree matches `toCls`.
            """
            try:
                @tailrec def loop(tree: Tree, count: Int): Tree =
                    treeCls = tree.tpe.classSymbol
                    report.log:
                        i"outer to {toCls} of {tree}: {tree.tpe}, looking for {atPhaseNoLater(lambdaLiftPhase)(outerAccName(treeCls.asClass)).show} in {treeCls}"
                    if (count == 0 or count < 0 and treeCls == toCls): tree
                    else:
                        enclClass = ctx.owner.lexicallyEnclosingClass.asClass

                        # lambdalift mangles local class names, which means we cannot
                        # reliably find outer accessors anymore
                        outerAcc =
                            atPhaseNoLater(lambdaLiftPhase):
                                match tree:
                                case (tree: This) if tree.symbol == enclClass and not enclClass.`is`(Trait):
                                    outerParamAccessor(enclClass)
                                case _: outerAccessor(treeCls.asClass)

                        assert(
                            outerAcc.exists,
                            i"failure to construct path from {ctx.owner.ownersIterator.toList}%/% to `this` of {toCls.showLocated};\n{treeCls.showLocated} does not have an outer accessor"
                        )
                        loop(tree.select(outerAcc).ensureApplied, count - 1)

                report.log(i"computing outerpath to {toCls} from {ctx.outersIterator.map(_.owner).toList}")
                loop(start, count)
            except ClassCastException as ex:
                raise new ClassCastException(i"no path exists from {ctx.owner.enclosingClass} to {toCls}")
