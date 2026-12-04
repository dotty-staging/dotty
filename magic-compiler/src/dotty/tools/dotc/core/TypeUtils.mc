# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
from .TypeErasure import ErasedValueType
from .Types import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Decorators import *
from .SymDenotations import *
from .Names import Name, TermName
from .Constants import Constant
from .Names import Name
from .StdNames import nme
from .config import Feature

open class TypeUtils:
    extension (_self_ : Type):
        open def isErasedValueType(using Context): Boolean =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            _self_.isInstanceOf[ErasedValueType]

        open def isPrimitiveValueType(using Context): Boolean =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            _self_.classSymbol.isPrimitiveValueClass

        open def isCheckedException(using Context): Boolean =
            """ Is this type a checked exception? This is the case if the type
                derives from Exception but not from RuntimeException. According to
                that definition Throwable is unchecked. That makes sense since you should
                neither throw nor catch `Throwable` anyway, so we should not define
                a capability to do so.
            """
            _self_.derivesFrom(defn.ExceptionClass) and not _self_.derivesFrom(defn.RuntimeExceptionClass)

        open def isByName: Boolean =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            _self_.isInstanceOf[ExprType]

        open def ensureMethodic(using Context): Type =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            match _self_ :
            case (_self_ : MethodicType): _self_
            case _: if (ctx.erasedTypes): MethodType(Nil, _self_) else: ExprType(_self_)

        open def widenToParents(using Context): Type =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            match _self_.parents:
            case Nil: _self_
            case ps: ps.reduceLeft(AndType(_, _))

        open def widenSkolems(using Context): Type =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            widenSkolemsMap =
                new TypeMap:
                    def apply(tp: Type) = mapOver(tp.widenSkolem)

            widenSkolemsMap(_self_)

        open def tupleElementTypes(using Context): Option[List[Type]] =
            """ The element types of this tuple type, which can be made up of EmptyTuple, TupleX and `*:` pairs"""
            tupleElementTypesUpTo(Int.MaxValue)

        open def tupleElementTypesUpTo(bound: Int, normalize: Boolean = True)(using Context): Option[List[Type]] =
            """ The element types of this tuple type, which can be made up of EmptyTuple, TupleX and `*:` pairs
                @param bound     The maximum number of elements that needs generating minus 1
                                 The generation will stop once more than bound elems have been generated
                @param normalize If true, normalize and dealias at each step.
                                 If false, never normalize and dealias only to find *:
                                 and EmptyTuple types. This is useful for printing.
            """
            def recur(tp: Type, bound: Int): Option[List[Type]] =
                if bound < 0: Some(Nil)
                else:
                    match (if normalize: tp.dealias.normalized else: tp).dealias:
                    case AppliedType(tycon, hd :: tl :: Nil) if tycon.isRef(defn.PairClass):
                        recur(tl, bound - 1).map(hd :: _)
                    case (tp: AppliedType) if defn.isTupleNType(tp) and normalize: Some(tp.args)  # if normalize is set, use the dealiased tuple
                    # otherwise rely on the default case below to print unaliased tuples.
                    case (tp: SkolemType): recur(tp.underlying, bound)
                    case (tp: SingletonType):
                        if tp.termSymbol == defn.EmptyTupleModule: Some(Nil)
                        else if normalize: recur(tp.widen, bound)
                        else: `None`
                    case (tp: TypeProxy) if not tp.typeSymbol.isClass:
                        if normalize:
                            st = tp.superType
                            if st `ne` tp: recur(st, bound) else: `None`
                        else: `None`
                    case _:
                        if defn.isTupleClass(tp.typeSymbol) and not normalize: Some(tp.dealias.argInfos) else: `None`

            recur(_self_.stripTypeVar, bound)

        open def isGenericTuple(using Context): Boolean =
            """ Is this a generic tuple but not already an instance of one of Tuple1..22?"""
            _self_.derivesFrom(defn.PairClass) and not defn.isTupleNType(_self_.widenDealias)

        open def isSmallGenericTuple(using Context): Boolean = genericTupleArityCompare < 0
        """ Is this a generic tuple that would fit into the range 1..22?
            In this case we need to cast it to make the TupleN members accessible.
            This works only for generic tuples of known size up to 22.
        """

        open def isLargeGenericTuple(using Context): Boolean = genericTupleArityCompare > 0
        """ Is this a generic tuple with an arity above 22?"""

        open def genericTupleArityCompare(using Context): Int =
            """ If this is a generic tuple with element types, compare the arity and return:
                  * -1, if the generic tuple is small (<= MaxTupleArity)
                  * 1, if the generic tuple is large (> MaxTupleArity)
                  * 0 if this isn't a generic tuple with element types
            """
            if _self_.isGenericTuple:
                _self_.widenTermRefExpr.tupleElementTypesUpTo(Definitions.MaxTupleArity).matchWith:
                    case Some(elems): if elems.length <= Definitions.MaxTupleArity: -1 else: 1
                    case _: 0
            else: 0

        open def isTupleXXLExtract(pat: Type)(using Context): Boolean =
            """ Is this a large generic tuple and is `pat` TupleXXL?
                TupleXXL.unapplySeq extracts values of type TupleXXL
                but large scrutinee terms are typed as large generic tuples.
                This allows them to hold on to their precise element types,
                but it means type-wise, the terms don't conform to the
                extractor's parameter type, so this method identifies case.
            """
            pat.typeSymbol == defn.TupleXXLClass and _self_.isLargeGenericTuple

        open def toNestedPairs(using Context): Type =
            """ The `*:` equivalent of an instance of a Tuple class"""
            match tupleElementTypes:
            case Some(types): TypeOps.nestedPairs(types)
            case `None`: raise new AssertionError("not a tuple")

        open def namedTupleElementTypesUpTo(bound: Int, derived: Boolean, normalize: Boolean = True)(using Context): List[(TermName, Type)] =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            def extractNamesTypes(nmes: Type, vals: Type): List[(TermName, Type)] =
                names =
                    nmes.tupleElementTypesUpTo(bound, normalize).getOrElse(Nil).map(_.dealias).map:
                        case ConstantType(Constant(str: String)): str.toTermName
                        case t: raise TypeError(em"Malformed NamedTuple: names must be string types, but {t} was found.")

                values = vals.tupleElementTypesUpTo(bound, normalize).getOrElse(Nil)
                names.zip(values)

            match (if normalize: _self_.normalized else: _self_).dealias:
            # for desugaring and printer, ignore derived types to avoid infinite recursion in NamedTuple.unapply
            case defn.NamedTupleDirect(nmes, vals): extractNamesTypes(nmes, vals)
            case t if not derived: Nil
            # default cause, used for post-typing
            case defn.NamedTuple(nmes, vals): extractNamesTypes(nmes, vals)
            case t: Nil

        open def namedTupleElementTypes(derived: Boolean)(using Context): List[(TermName, Type)] =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            namedTupleElementTypesUpTo(Int.MaxValue, derived)

        open def normalizedTupleType(using Context): Type =
            """ If this is a generic tuple type with arity <= MaxTupleArity, return the
                corresponding TupleN type, otherwise return this.
            """
            if _self_.isGenericTuple:
                match _self_.tupleElementTypes:
                case Some(elems) if elems.size <= Definitions.MaxTupleArity: defn.tupleType(elems)
                case _: _self_
            else: _self_

        open def isNamedTupleType(using Context): Boolean =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            match _self_.normalized.dealias:
            case defn.NamedTuple(_, _): True
            case _: False

        open def stripNamedTuple(using Context): Type =
            """ Drop all named elements in tuple type"""
            match _self_.normalized.dealias:
            case defn.NamedTuple(_, vals): vals
            case AnnotatedType(tp, annot) as _self_ :
                tp1 = tp.stripNamedTuple
                if tp1 `ne` tp: AnnotatedType(tp1, annot) else: _self_
            case _: _self_

        open def refinedWith(name: Name, info: Type)(using Context) = RefinedType(_self_, name, info)
        """ A decorator that provides methods on types
            that are needed in the transformer pipeline.
        """

        open def takesParams(using Context): Boolean =
            """ Is this type a methodic type that takes at least one parameter?"""
            match _self_.stripPoly:
            case (mt: MethodType): mt.paramNames.nonEmpty or mt.resType.takesParams
            case _: False

        open def takesImplicitParams(using Context): Boolean =
            """ Is this type a methodic type that takes implicit parameters (both old and new) at some point?"""
            match _self_.stripPoly:
            case (mt: MethodType): mt.isImplicitMethod or mt.resType.takesImplicitParams
            case _: False

        open def isTransparent(traitOnly: Boolean = False)(using Context): Boolean =
            """ Is this a type deriving only from transparent classes?
                @param traitOnly  if true, all class symbols must be transparent traits
            """
            match _self_ :
            case AndType(tp1, tp2): tp1.isTransparent(traitOnly) and tp2.isTransparent(traitOnly)
            case _:
                cls = _self_.underlyingClassRef(refinementOK = False).typeSymbol
                cls.isTransparentClass and (not traitOnly or cls.`is`(Trait))

        open def isThisTypeOf(cls: Symbol)(using Context) =
            """ Is this type the ThisType of class `cls?`. Note we can't use `self eq cls.thisType` for this,
                since ThisTypes take TermRef parameters and semantically equal TermRefs could have different
                forms (for instance one could use as a prefix the ThisType of an enclosing static module or package,
                and the other could select it from something further out)
            """
            match _self_ :
            case (_self_ : Types.ThisType): _self_.cls == cls
            case _: False

        open def makePackageObjPrefixExplicit(using Context): Type =
            """ If `self` is of the form `p.x` where `p` refers to a package
                but `x` is not owned by a package, expand it to

                    p.package.x
            """
            def tryInsert(tpe: NamedType, pkgClass: SymDenotation): Type =
                match pkgClass:
                case (pkg: PackageClassDenotation):
                    var sym := tpe.symbol
                    if not sym.exists and tpe.denot.isOverloaded:
                        # we know that all alternatives must come from the same package object, since
                        # otherwise we would get "is already defined" errors. So we can take the first
                        # symbol we see.
                        sym := tpe.denot.alternatives.head.symbol
                    pobj = pkg.packageObjFor(sym)
                    if pobj.exists: tpe.derivedSelect(pobj.termRef) else: tpe
                case _: tpe

            match _self_ :
            case (tpe: NamedType):
                if tpe.prefix.refersToPackage: tryInsert(tpe, tpe.prefix.packageClass) else: tpe
            case tpe: tpe

        open def packageClass(using Context): Symbol =
            """ If this type refers to a package, the class representing that package,
                otherwise NoSymbol.
            """
            match _self_.stripped:
            case (_self_ : ThisType) if _self_.cls.`is`(Package): _self_.cls
            case (_self_ : TermRef) if _self_.symbol.`is`(Package): _self_.symbol.moduleClass
            case _: NoSymbol

        open def refersToPackage(using Context): Boolean = packageClass.exists
        """ A decorator that provides methods on types
            that are needed in the transformer pipeline.
        """

        open def stripRefinement: Type =
            """ Strip all outer refinements off this type"""
            match _self_ :
            case (_self_ : RefinedOrRecType): _self_.parent.stripRefinement
            case seld: _self_

        open def applicableConstructors(argTypes: List[Type], adaptVarargs: Boolean)(using Context): List[Symbol] =
            """ The constructors of this type that are applicable to `argTypes`, without needing
                an implicit conversion. Curried constructors are always excluded.
                @param adaptVarargs   if true, allow a constructor with just a varargs argument to
                                      match an empty argument list.
            """
            def isApplicable(constr: Symbol): Boolean =
                def recur(ctpe: Type): Boolean =
                    match ctpe:
                    case (ctpe: PolyType):  # no need to know instances
                        if argTypes.isEmpty: recur(ctpe.resultType) else: recur(ctpe.instantiate(_self_.argTypes))
                    case (ctpe: MethodType):
                        var paramInfos := ctpe.paramInfos
                        if adaptVarargs and paramInfos.length == argTypes.length + 1 and atPhaseNoLater(Phases.elimRepeatedPhase)(constr.info.isVarArgsMethod):
                            #[ accept missing argument for varargs parameter ]# paramInfos := paramInfos.init
                        argTypes.corresponds(paramInfos)(_ <:< _) and not ctpe.resultType.isInstanceOf[MethodType]
                    case _: False

                recur(constr.info)

            _self_.decl(nme.CONSTRUCTOR).altsWith(isApplicable).map(_.symbol)

        open def showRef(using Context): String =
            """ A decorator that provides methods on types
                that are needed in the transformer pipeline.
            """
            match _self_ :
            case (_self_ : SingletonType): ctx.printer.toTextRef(_self_).show
            case _: _self_.show

        open def hasMeaningfulParamNames(using Context): Boolean =
            """ True if `tp` is a method or poly type whose term parameter names are
                worth surfacing in printed types and capture sets — they are
                user-given (not all `x$N` synthetic, not all `_$N` wildcard) and there
                is at least one of them.
            """
            match _self_ :
            case (mt: MethodType):
                mt.paramNames.nonEmpty and not mt.allParamNamesSynthetic
                and not mt.paramNames.forall(_.`is`(NameKinds.WildcardParamName))
            case (pt: PolyType): pt.resType.hasMeaningfulParamNames
            case _: False

        open def curryPolyFunction(psym: Symbol)(using Context): Type =
            """ If `psym` is `PolyFunction` and `self` is a method type with more
                than one parameter section, convert the result type of `self` to a
                FunctionType. This is needed to convert old representations of
                polymorphic function types to new ones, which use the curried representation.
                Old representations can come from pre 3.10 Tasty files, either as types
                or as type trees.
            """
            match _self_ :
            case (_self_ : MethodOrPoly) if psym == defn.PolyFunctionClass:
                match _self_.resType:
                case (res: MethodOrPoly): _self_.derivedLambdaType(resType = res.toFunctionType())
                case _: _self_
            case _: _self_

    extension (_self_ : AppliedType):
        open def derivedFlexibleType(hi: Type)(using Context): Type =
            match _self_ :
            case FlexibleType(hi0) if hi `eq` hi0: _self_
            case _: FlexibleType.make(hi)
end TypeUtils
