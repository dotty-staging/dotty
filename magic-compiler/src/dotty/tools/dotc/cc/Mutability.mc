# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import FunctionOrMethod, PathSelectionProto, captureSet, derivedCapturingType, derivedFunctionOrMethod, derivesFromCapTrait, derivesFromStateful, isArrayUnderStrictMut, isBoxed, stripCapturing
from .core import *
from .Symbols import *
from .Types import *
from .Flags import *
from .Contexts import *
from .Names import *
from .Decorators import *
from .Capabilities import *
from .util import SrcPos
from .config.Printers import capt
from .config import Feature
from .ast.tpd import Tree
from .typer.ProtoTypes import LhsProto
from .StdNames import nme

object Mutability:
    """ Handling mutability and read-only access"""
    private enum Exclusivity:
        """ Either OK, or a reason why capture set cannot be exclusive"""
        derive CanEqual
        case OK

        case NotInUpdateMethod(sym: Symbol, cls: Symbol)
        """ Enclosing symbol `sym` is a method of class `cls`, but not an update method"""

        case OutsideClass(cls: Symbol)
        """ Access to `this` from outside its class (not sure this can happen)"""

        case ReadOnly(tp: Type)
        """ A prefix type `tp` has a read-only capture set"""

        def isOK: Boolean = self == OK
        def andAlso(that: Exclusivity): Exclusivity = if self == OK: that else: self

        def description(qualType: Type)(using Context): String =
            """ A textual description why `qualType` is not exclusive"""
            match self.runtimeChecked:
            case Exclusivity.ReadOnly(tp):
                if qualType is tp: i"its capture set {qualType.captureSet} is read-only"
                else: i"the capture set {tp.captureSet} of its prefix {tp} is read-only"
            case Exclusivity.NotInUpdateMethod(sym: Symbol, cls: Symbol):
                i"the access is in {sym}, which is not an update method"
            case Exclusivity.OutsideClass(cls: Symbol): i"the access from is from ouside {cls}"
    end Exclusivity

    extension (sym: Symbol):
        def isUpdateMethod(using Context): Boolean =
            """ An update method is either a method marked with `update` or a setter
                of a field of a Stateful class that's not annotated with @uncheckedCaptures.
                `update` is implicit for `consume` methods of Stateful classes.
            """
            sym.isAllOf(Mutable | Method) and (not sym.`is`(Accessor) or (sym.isSetter and sym.owner.derivesFrom(defn.Caps_Stateful) and not sym.field.hasAnnotation(defn.UntrackedCapturesAnnot)))
            or sym.name == nme.update and sym.owner.isArrayUnderStrictMut

        def isReadOnlyMember(using Context): Boolean =
            """ A read-only member is a lazy val or a method that is not an update method."""
            sym.isOneOf(MethodOrLazy) and not sym.isUpdateMethod

        private def inExclusivePartOf(cls: Symbol)(using Context): Exclusivity =
            from .Exclusivity import *
            if sym == cls: OK  # we are directly in `cls` or in one of its constructors
            else if sym.isUpdateMethod: OK
            else if sym.owner == cls:
                if sym.isConstructor or not sym.isOneOf(MethodOrLazy): OK else: NotInUpdateMethod(sym, cls)
            else if sym.isRoot: OutsideClass(cls)
            else: sym.owner.inExclusivePartOf(cls)

    extension (tp: Type):
        def isStatefulType(varsOnly: Boolean = False)(using Context): Boolean =
            """ Is this a type extending `Stateful` that has update methods or mutable fields?
                Disregard mutable fields with @untrackedCaptures annotations.
                @param varsOnly if true, disregard all update methods and search only for mutabe fields
            """
            tp.derivesFromStateful and tp.membersBasedOnFlags(Mutable, EmptyFlags).exists(mbr =>
                mbr.symbol.isUpdateMethod and not varsOnly
                or mbr.symbol.isMutableVar and not mbr.symbol.hasAnnotation(defn.UntrackedCapturesAnnot)
            )

        private def exclusivity(required: Boolean)(using Context): Exclusivity =
            """ OK, except if `tp` extends `Stateful` but `tp`'s capture set is non-exclusive
                @param required  if true, exclusivity can be obtained by setting the mutability
                                 status of some capture set variable from Ignored to Writer.
            """
            if tp.derivesFromStateful:
                match tp:
                case (tp: Capability) if tp.isExclusive(required): Exclusivity.OK
                case _: if tp.captureSet.isExclusive(required): Exclusivity.OK else: Exclusivity.ReadOnly(tp)
            else: Exclusivity.OK

        private def exclusivityInContext(required: Boolean = False)(using Context): Exclusivity =
            """ Test conditions (1) and (2) listed in `adaptReadOnly` below
                @param required  if true, exclusivity can be obtained by setting the mutability
                                 status of some capture set variable from Ignored to Writer.
            """
            match tp:
            case (tp: ThisType):
                if tp.derivesFromStateful: ctx.owner.inExclusivePartOf(tp.cls) else: Exclusivity.OK
            case (tp: TermRef):
                match tp.info:
                case (tp1: SingletonType): tp1.exclusivityInContext(required)
                case _:
                    preEx =
                        match tp.prefix:
                        case (prefix: Capability): prefix.exclusivityInContext(required)
                        case _: Exclusivity.OK

                    preEx.andAlso(tp.exclusivity(required))
            case _: tp.exclusivity(required)

        def captureSetInContext(using Context): CaptureSet =
            """ The capture set of `tp`, mapped to its read-only version if `tp`
                is not exclusive in the current context.
            """
            if tp.exclusivityInContext().isOK: tp.captureSet else: tp.captureSet.readOnly

        def expectsReadOnly(using Context): Boolean =
            match tp:
            case (tp: PathSelectionProto):
                tp.selector.isReadOnlyMember or tp.selector.isMutableVar and tp.pt != LhsProto
            case _:
                tp.isValueType
                and (not tp.isStatefulType() or tp.captureSet.mutability == CaptureSet.Mutability.Reader)

    extension (ref: TermRef | ThisType):
        def adjustReadOnly(pt: Type)(using Context): Capability =
            """ Map `ref` to `ref.readOnly` if its type extends Mutable, and one of the
                following is true:
                  - it appears in a non-exclusive context,
                  - the expected type is a value type that is not a stateful type,
                  - the expected type is a read-only selection
            """
            if ref.derivesFromStateful and (pt.expectsReadOnly or ref.exclusivityInContext() != Exclusivity.OK): ref.readOnly else: ref.showing(
                i"Adjust RO {ref} vs {pt} = {result}",
                capt
            )

    def checkUpdate(qualType: Type, pos: SrcPos)(msg: => String)(using Context): Unit =
        """ Check that we can call an update method of `qualType` or perform an assignment
            of a field of `qualType`.
        """
        match qualType.exclusivityInContext(required = True):
        case Exclusivity.OK: ()
        case err: report.error(em"{msg}\nsince {err.description(qualType)}.", pos)

    private def adaptReadOnlyToExpected(actual: Type, expected: Type)(using Context): Type =
        """ Perform step (3) of adaptReadOnly below.

            If actual is a capturing type T^C extending Stateful, and expected is an
            unboxed non-singleton value type not extending mutable, widen the capture
            set `C` to `ro(C).reader`.
            The unboxed condition ensures that the expected type is not a type variable
            that's upper bounded by a read-only type. In this case it would not be sound
            to widen to the read-only set, since that set can be propagated
            by the type variable instantiation.
        """
        reporting.trace(i"improv ro {actual} vs {expected}"):
            match actual.dealiasKeepAnnots:
            case CapturingType(parent, refs) as actual:
                parent1 = adaptReadOnlyToExpected(parent, expected)

                refs1 =
                    if parent1.derivesFromStateful and expected.isValueType and (not expected.derivesFromStateful or expected.captureSet.isAlwaysReadOnly) and not expected.isSingleton:
                        refs.readOnly
                    else: refs

                actual.derivedCapturingType(parent1, refs1)
            case FunctionOrMethod(aargs, ares) as actual:
                match expected.dealias.stripCapturing:
                case FunctionOrMethod(eargs, eres):
                    actual.derivedFunctionOrMethod(aargs, adaptReadOnlyToExpected(ares, eres))
                case _: actual
            case AppliedType(atycon, aargs) as actual:
                def improveArgs(aargs: List[Type], eargs: List[Type], formals: List[ParamInfo]): List[Type] =
                    match aargs:
                    case (aarg :: aargs1) as aargs:
                        aarg1 =
                            if formals.head.paramVariance.`is`(Covariant): adaptReadOnlyToExpected(aarg, eargs.head) else: aarg

                        aargs.derivedCons(aarg1, improveArgs(aargs1, eargs.tail, formals.tail))
                    case Nil: aargs

                expected1 = expected.dealias.stripCapturing
                esym = expected1.typeSymbol
                match expected1:
                case AppliedType(etycon, eargs):
                    if atycon.typeSymbol == esym:
                        actual.derivedAppliedType(atycon, improveArgs(aargs, eargs, etycon.typeParams))
                    else if esym.isClass:
                        # This case is tricky: Try to lift actual to the base type with class `esym`,
                        # improve the resulting arguments, and figure out if anything can be
                        # deduced from that for the original arguments.
                        match actual.baseType(esym):
                        case AppliedType(_, bargs) as base:
                            # If any of the base type arguments can be improved, check
                            # whether they are the same as an original argument, and in this
                            # case improve the original argument.
                            iargs = improveArgs(bargs, eargs, etycon.typeParams)
                            if iargs is not bargs:
                                updates =
                                    [(aarg, iarg) for (barg, iarg) in bargs.lazyZip(iargs) if barg is not iarg for aarg in aargs.find(_ is barg)]

                                if updates.nonEmpty: AppliedType(atycon, aargs.map(updates.toMap)) else: actual
                            else: actual
                        case _: actual
                    else: actual
                case _: actual
            case RefinedType(aparent, aname, ainfo) as actual:
                match expected.dealias.stripCapturing:
                case RefinedType(eparent, ename, einfo) if aname == ename:
                    actual.derivedRefinedType(
                        adaptReadOnlyToExpected(aparent, eparent),
                        aname,
                        adaptReadOnlyToExpected(ainfo, einfo)
                    )
                case _: actual
            case AnnotatedType(parent, ann) as actual:
                actual.derivedAnnotatedType(adaptReadOnlyToExpected(parent, expected), ann)
            case _: actual
    end adaptReadOnlyToExpected

    def adaptReadOnly(actual: Type, original: Type, expected: Type, tree: Tree)(using Context): Type =
        """ Adapt type `actual` so that it represents a read-only access
            if needed. `actual` is the widened version of original with capture
            set improved by the VAR rule. One of the following conditions must hold for
            adaptions to be applied (see modularity.md, section "Read-Only Accesses" for context):
             1. The `original` reference is a `this` of a type extending Stateful and
                the access is not from an update method of the class of `this`.
             2. The `original` reference refers to a type extending Stateful and is a path
                where a prefix of that path has a read-only capture set.
             3. The expected type corresponding to some part of `actual` that refers
                to a type extending Stateful is a value type that is not a stateful type.
                In that case this part is adapted to a read-only capture set.
        """
        match adaptReadOnlyToExpected(actual, expected):
        case CapturingType(parent, refs) as improved if parent.derivesFromStateful and expected.isValueType and refs.isExclusive() and not original.exclusivityInContext().isOK:
            improved.derivedCapturingType(parent, refs.readOnly).showing(
                i"Adapted readonly {improved} for {tree} with original = {original} in {ctx.owner} --> {result}",
                capt
            )
        case improved: improved

    def freeze(tp: Type, pos: SrcPos)(using Context): Type =
        """ Apply `caps.freeze(...)`. Strip all capture sets of covariant Mutable
            types, turning them into `CaptureSet.emptyOfMutable`. Only Mutable types
            that contribute to the overall capture set are considered, since that is the
            set analyzed by consume/use checking. That means that double-flip covariant
            and boxed capture sets are not dropped.
        """
        match tp.widen:
        case CapturingType(parent, refs) as tpw if parent.derivesFromCapTrait(defn.Caps_Mutable) and not tpw.isBoxed:
            if not Feature.sepChecksEnabled:
                report.warning(
                    em"freeze is safe only if separation checking is enabled.\n              |You can enable separation checking with the language import\n              |\n              |   import language.experimental.separationChecking",
                    pos
                )
            tpw.derivedCapturingType(parent, CaptureSet.emptyOfStateful)
        case _: tp
end Mutability
