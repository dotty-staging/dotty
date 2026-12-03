# package dotty.tools
# package dotc
# package typer
from .backend.sjs import JSDefinitions
from .core import *
from .core.TypeErrors import CyclicReference
from .ast import TreeTypeMap, tpd, untpd
from .util.Spans import *
from .util.Stats import monitored, record
from .printing import Printer, Showable
from .printing.Texts import *
from .Contexts import *
from .Types import *
from .Flags import *
from .Mode import ImplicitsEnabled
from .NameKinds import ContextBoundParamName, LazyImplicitName
from .Symbols import *
from .Types import *
from .Decorators import *
from .Names import *
from .StdNames import *
from .ProtoTypes import *
from .ErrorReporting import *
from .Inferencing import fullyDefinedType, isFullyDefined, ForceDegree
from .Scopes import newScope
from .Typer import BindingPrec
from .BindingPrec import *
from .Hashable import *
from .util import EqHashMap, Stats
from .config import Config, Feature, SourceVersion
from .Feature import migrateTo3, sourceVersion
from .config.Printers import implicits, implicitsDetailed
from .collection import mutable
from .reporting import *
from .reporting.messages import GivenSearchPriorityWarning, ImplicitSearchTooLargeWarning, MissingImplicitArgument
from .Message import Note
from .transform import Splicer
from .annotation import tailrec
from .NullOpsDecorator import stripNull
from .magic.MagicTyper import withoutInapplicableConversions
from scala.annotation.internal import sharable
from scala.annotation import nowarn, threadUnsafe
from scala.compiletime import uninitialized
from .Implicits import *

trait ImplicitRunInfo:
    """ Info relating to implicits that is kept for one run"""
    val self: Run
    private val _self_ : {self} = self
    private val implicitScopeCache = util.EqHashMap[Type, OfTypeImplicits]()

    private def isExcluded(sym: Symbol) =
        if migrateTo3: False else: sym.`is`(Package) or sym.isPackageObject

    private def isAnchor(sym: Symbol) =
        """ Is `sym` an anchor type for which givens may exist? Anchor types are classes,
            opaque type aliases, match aliases and abstract types, but not type parameters
            or package objects.
        """
        sym.isClass and not isExcluded(sym) or sym.isOpaqueAlias or sym.`is`(Deferred, butNot = Param)
        or sym.info.isMatchAlias

    private def computeIScope(rootTp: Type)(using Context): OfTypeImplicits =
        object collectParts extends TypeTraverser:
            private var parts: mutable.LinkedHashSet[Type] := uninitialized
            private val partSeen = mutable.Set.empty[Type]

            def traverse(t: Type) =
                ctx.handleRecursive("collectParts of", t):
                    if partSeen.contains(t): ()
                    else if implicitScopeCache.contains(t): parts += t
                    else:
                        partSeen += t
                        match t.dealias:
                        case (t: TypeRef):
                            if isAnchor(t.symbol):
                                parts += t
                                traverse(t.prefix)
                            else: traverse(t.underlying)
                        case (t: TermRef):
                            if not isExcluded(t.symbol):
                                traverse(t.info)
                                traverse(t.prefix)
                        case (t: ThisType) if t.cls.`is`(Module) and t.cls.isStaticOwner:
                            traverse(t.cls.sourceModule.termRef)
                        case (t: ThisType): traverse(t.tref)
                        case (t: ConstantType): traverse(t.underlying)
                        case (t: TypeParamRef):
                            assert(
                                not ctx.typerState.constraint.contains(t),
                                i"`wildApprox` failed to remove uninstantiated {t}"
                            )
                            traverse(t.underlying)
                        case (t: TermParamRef): traverse(t.underlying)
                        case (t: TypeLambda):
                            for p in t.paramRefs: partSeen += p
                            traverseChildren(t)
                        case t: traverseChildren(t)

            def apply(tp: Type): collection.Set[Type] =
                parts := mutable.LinkedHashSet.empty
                partSeen.clear()
                traverse(tp)
                parts
        end collectParts

        seen = mutable.Set.empty[Type]
        incomplete = mutable.Set.empty[Type]

        def collectCompanions(tp: Type, parts: collection.Set[Type]): TermRefSet =
            companions = new TermRefSet

            def iscopeRefs(t: Type): TermRefSet =
                match implicitScopeCache.lookup(t):
                case (imps: OfTypeImplicits): imps.companionRefs
                case None:
                    if seen.contains(t):
                        incomplete += tp  # all references for `t` will be accounted for in `seen` so we return `EmptySet`.
                        TermRefSet.empty  # on the other hand, the refs of `tp` are now inaccurate, so `tp` is marked incomplete.
                    else:
                        seen += t
                        val `is` = recur(t)
                        if not implicitScopeCache.contains(t): incomplete += tp
                        `is`.companionRefs
            end iscopeRefs

            def addCompanion(pre: Type, companion: Symbol) =
                if companion.exists and not companion.isAbsent() and companion.isAccessibleFrom(pre):
                    companions += TermRef(pre, companion)

            def addCompanions(t: Type) =
                match implicitScopeCache.lookup(t):
                case (iscope: OfTypeImplicits): companions ++= iscope.companionRefs
                case None:
                    match t:
                    case (t: TypeRef):
                        sym = t.symbol
                        pre = t.prefix
                        addPath(pre)
                        addCompanion(
                            pre,
                            if sym.isClass: sym.companionModule else: pre.member(sym.name.toTermName).suchThat(companion => companion.`is`(Module) and companion.owner == sym.owner).symbol
                        )
                        # The companion of `js.|` defines an implicit conversions from
                        # `A | Unit` to `js.UndefOrOps[A]`. To keep this conversion in scope
                        # in Scala 3, where we re-interpret `js.|` as a real union, we inject
                        # it in the scope of `Unit`.
                        if t.isRef(defn.UnitClass) and ctx.settings.scalajs.value:
                            companions += JSDefinitions.jsdefn.UnionOpsModuleRef
                        if sym.isClass: for p in t.parents: companions ++= iscopeRefs(p)
                        else: companions ++= iscopeRefs(t.underlying)
            end addCompanions

            def addPath(pre: Type): Unit =
                match pre.dealias:
                case (pre: ThisType) if pre.cls.`is`(Module) and pre.cls.isStaticOwner:
                    addPath(pre.cls.sourceModule.termRef)
                case (pre: TermRef) if not isExcluded(pre.symbol):
                    match pre.info:
                    case (info: SingletonType): addPath(info)
                    case (info: TypeRef) if info.symbol.`is`(Module):
                        addCompanion(info.prefix, info.symbol.sourceModule)
                        addPath(info.prefix)
                    case _:
                        companions += pre
                        addPath(pre.prefix)
                case _: ()

            parts.foreach(addCompanions)
            companions
        end collectCompanions

        def recur(tp: Type): OfTypeImplicits =
            parts = collectParts(tp)
            companions = collectCompanions(tp, parts)
            result = OfTypeImplicits(tp, companions)(runContext)
            if Config.cacheImplicitScopes and tp.hash != NotCached and (tp `eq` rootTp) or not incomplete.contains(tp):  # first type traversed is always cached  # other types are cached if they are not incomplete
                implicitScopeCache(tp) := result
            result

        record(i"computeIScope")
        recur(rootTp)
    end computeIScope

    open def implicitScope(tp: Type)(using Context): OfTypeImplicits =
        """ The implicit scope of a type `tp`, which is specified by the following definitions.

            A reference is an _anchor_ if it refers to an object, a class, a trait, an
            abstract type, an opaque type alias, or a match type alias. References to
            packages and package objects are anchors only under -source:3.0-migration.

            The _anchors_ of a type `T` is a set of references defined as follows:

             - If `T` is a reference to an anchor, `T` itself plus, if `T` is of the form
               `P#A`, the anchors of `P`.
             - If `T` is an alias of `U`, the anchors of `U`.
             - If `T` is a reference to a type parameter, the union of the anchors of both of its bounds.
             - If `T` is a singleton reference, the anchors of its underlying type, plus,
               if `T` is of the form `(P#x).type`, the anchors of `P`.
             - If `T` is the this-type of a static object, the anchors of a term reference to that object.
             - If `T` is some other this-type `P.this.type`, the anchors of `P`.
             - If `T` is match type or an applied match alias, the anchors of the normalization of `T`.
             - If `T` is some other type, the union of the anchors of each constituent type of `T`.

            The _implicit scope_ of a type `tp` is the smallest set S of term references (i.e. TermRefs)
            such that

             - If `T` is a reference to a class, S includes a reference to the companion object
               of the class, if it exists, as well as the implicit scopes of all of `T`'s parent classes.
             - If `T` is a reference to an object, S includes `T` itself as well as
               the implicit scopes of all of `T`'s parent classes.
             - If `T` is a reference to an opaque type alias named `A`, S includes
               a reference to an object `A` defined in the same scope as the type, if it exists,
               as well as the implicit scope of `T`'s underlying type or bounds.
             - If `T` is a reference to an an abstract type or unreducible match type alias named `A`,
               S includes a reference to an object `A` defined in the same scope as the type,
               if it exists, as well as the implicit scopes of `T`'s lower and upper bound,
               if present.
             - If `T` is a reference to an anchor of the form `p.A` then S also includes
               all term references on the path `p`.
             - If `T` is some other type, S includes the implicit scopes of all anchors of `T`.
        """
        match implicitScopeCache.lookup(tp):
        case (imps: OfTypeImplicits):
            record("implicitScope cache hit")
            imps
        case None:
            record(i"implicitScope")

            liftToAnchors =
                new TypeMap:
                    override def stopAt = StopAt.Static
                    private val seen = mutable.Set.empty[Type]

                    override def derivedTypeBounds(tp: TypeBounds, lo: Type, hi: Type): Type =
                        if lo.exists and hi.exists: super.derivedTypeBounds(tp, lo, hi) else: NoType
                    # Survive inaccessible types, for instance in i21543.scala.

                    def applyToUnderlying(t: TypeProxy) =
                        if seen.contains(t): WildcardType
                        else:
                            seen += t
                            match t.underlying:
                            case TypeBounds(lo, hi):
                                if lo.isBottomTypeAfterErasure: apply(hi) else: AndType.make(apply(lo), apply(hi))
                            case u: apply(u)

                    def apply(t: Type) =
                        match t.dealias.normalized:
                        case (t: TypeRef): if t.symbol.isClass or isAnchor(t.symbol): t else: applyToUnderlying(t)
                        case (t: TypeVar): apply(t.underlying)
                        case (t: ParamRef): applyToUnderlying(t)
                        case (t: ConstantType): apply(t.underlying)
                        case AppliedType(tycon, args) as t if not tycon.typeSymbol.isClass:
                            # To prevent arguments to be reduced away when re-applying the tycon bounds,
                            # we collect all parts as elements of a tuple. See i21951.scala for a test case.
                            apply(defn.tupleType(tycon :: args))
                        case t: mapOver(t)
            end liftToAnchors

            liftedTp = liftToAnchors(tp)
            if liftedTp `eq` tp:
                record(i"implicitScope unlifted")
                computeIScope(tp)
            else:
                record("implicitScope lifted")
                liftedIScope = implicitScopeCache.getOrElse(liftedTp, computeIScope(liftedTp))
                result = OfTypeImplicits(tp, liftedIScope.companionRefs)(runContext)
                implicitScopeCache(tp) := result
                result
    end implicitScope

    #[protected]# open def reset(): Unit = implicitScopeCache.clear()
end ImplicitRunInfo
