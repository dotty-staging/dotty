# package dotty.tools
# package dotc
# package core
from .Contexts import *
from .Types import *
from .Symbols import *
from .Names import *
from .Flags import *
from .Denotations import SingleDenotation
from .Decorators import *
from .collection import mutable
from .config.SourceVersion import future
from .config.Feature import sourceVersion

object CheckRealizable:
    """ Realizability status"""
    sealed abstract class Realizability(val msg: String):
        def andAlso(other: => Realizability): Realizability = if (self == Realizable): other else: self

        def mapError(f: Realizability => Realizability): Realizability =
            if (self == Realizable): self else: f(self)

    object Realizable extends Realizability("")
    object NotConcrete extends Realizability(" is not a concrete type")
    open class NotFinal(sym: Symbol)(using Context) extends Realizability(i" refers to nonfinal {sym}")
    open class HasProblemBounds(name: Name, info: Type)(using Context) extends Realizability(i" has a member {name} with possibly conflicting bounds {info.bounds.lo} <: ... <: {info.bounds.hi}")
    open class HasProblemBaseArg(typ: Type, argBounds: TypeBounds)(using Context) extends Realizability(i" has a base type {typ} with possibly conflicting parameter bounds {argBounds.lo} <: ... <: {argBounds.hi}")
    open class HasProblemBase(base1: Type, base2: Type)(using Context) extends Realizability(i" has conflicting base types {base1} and {base2}")
    open class HasProblemField(fld: SingleDenotation, problem: Realizability)(using Context) extends Realizability(i" has a member {fld} which is not a legal path\nsince {fld.symbol.name}: {fld.info}{problem.msg}")

    open class ProblemInUnderlying(tp: Type, problem: Realizability)(using Context) extends Realizability(i"s underlying type {tp}{problem.msg}"):
        assert(problem != Realizable)

    def realizability(tp: Type)(using Context): Realizability = (new CheckRealizable).realizability(tp)

    def boundsRealizability(tp: Type)(using Context): Realizability =
        (new CheckRealizable).boundsRealizability(tp)

open class CheckRealizable(using Context):
    """ Compute realizability status.

       A type T is realizable iff it is inhabited by non-null values. This ensures that its type members have good bounds
       (in the sense from DOT papers). A type projection T#L is legal if T is realizable, and can be understood as
       Scala 2's `v.L forSome { val v: T }`.

       In general, a realizable type can have multiple inhabitants, hence it need not be stable (in the sense of
       Type.isStable).
    """
    from .CheckRealizable import *

    private val checkedFields: mutable.Set[Symbol] = mutable.LinkedHashSet.empty[Symbol]
    """ A set of all fields that have already been checked. Used
        to avoid infinite recursions when analyzing recursive types.
    """

    private def isLateInitialized(sym: Symbol) = sym.`is`(Lazy, butNot = Module)
    """ Is symbol's definition a lazy or erased val?
        (note we exclude modules here, because their realizability is ensured separately)
    """

    open def realizability(tp: Type): Realizability =
        """ The realizability status of given type `tp`"""
        match tp.dealias:
        #[
         * A `TermRef` for a path `p` is realizable if
         * - `p`'s type is stable and realizable, or
         * - its underlying path is idempotent (that is, *stable*), total, and not null.
         * We don't check yet the "not null" clause: that will require null-safety checking.
         *
         * We assume that stability of tp.prefix is checked elsewhere, since that's necessary for the path to be legal in
         * the first place.
        ]#
        case (tp: TermRef):
            sym = tp.symbol
            lazy val tpInfoRealizable = realizability(tp.info)
            if (sym.`is`(StableRealizable)): realizability(tp.prefix)
            else:
                r =
                    if (sym.isStableMember and not isLateInitialized(sym)):
                        # it's realizable because we know that a value of type `tp` has been created at run-time
                        Realizable
                    else if (not sym.isEffectivelyFinal):
                        # it's potentially not realizable since it might be overridden with a member of nonrealizable type
                        new NotFinal(sym)
                    else:
                        # otherwise we need to look at the info to determine realizability
                        # roughly: it's realizable if the info does not have bad bounds
                        tpInfoRealizable.mapError(r => new ProblemInUnderlying(tp, r))

                r `andAlso` local:
                    if (sym.isStableMember): sym.setFlag(StableRealizable)  # it's known to be stable and realizable
                    realizability(tp.prefix)
                `mapError` local:
                    r =>
                        if (tp.info.isStable and tpInfoRealizable == Realizable):
                            # A mutable path is in fact stable and realizable if it has a realizable singleton type.

                            sym.setFlag(StableRealizable)
                            Realizable
                        else: r
        case (_: SingletonType) | NoPrefix: Realizable
        case tp:
            if not MatchTypes.isConcrete(tp): NotConcrete
            else: boundsRealizability(tp).andAlso(memberRealizability(tp))

    private def refinedNames(tp: Type): Set[Name] =
        match tp.dealias:
        case (tp: RefinedType): refinedNames(tp.parent) + tp.refinedName
        case (tp: AndType): refinedNames(tp.tp1) ++ refinedNames(tp.tp2)
        case (tp: OrType): refinedNames(tp.tp1) ++ refinedNames(tp.tp2)
        case (tp: TypeProxy): refinedNames(tp.superType)
        case _: Set.empty

    private def boundsRealizability(tp: Type) =
        """ `Realizable` if `tp` has good bounds, a `HasProblem...` instance
            pointing to a bad bounds member otherwise. "Has good bounds" means:

              - all type members have good bounds
              - all refinements of the underlying type have good bounds
              - all base types are class types, and if their arguments are wildcards
                they have good bounds.
              - base types do not appear in multiple instances with different arguments.
                (depending on the simplification scheme for AndTypes employed, this could
                 also lead to base types with bad bounds).
        """
        memberProblems =
            withMode(Mode.CheckBoundsOrSelfType):
                [new HasProblemBounds(mbr.name, mbr.info) for mbr in tp.nonClassTypeMembers if not (mbr.info.loBound <:< mbr.info.hiBound)]

        refinementProblems =
            withMode(Mode.CheckBoundsOrSelfType):
                [new HasProblemBounds(name, mbr.info) for name in refinedNames(tp) if (name.isTypeName) for mbr in tp.member(name).alternatives if not (mbr.info.loBound <:< mbr.info.hiBound)]

        def baseTypeProblems(base: Type) =
            match base:
            case AndType(base1, base2): new HasProblemBase(base1, base2) :: Nil
            case base:
                base.argInfos.collect:
                    case TypeBounds(lo, hi) as bounds if not (lo <:< hi): new HasProblemBaseArg(base, bounds)

        baseProblems = tp.baseClasses.map(_.baseTypeOf(tp)).flatMap(baseTypeProblems)
        baseProblems.foldLeft(refinementProblems.foldLeft(memberProblems.foldLeft(Realizable: Realizability)(_ `andAlso` _))(_ `andAlso` _)):
            _ `andAlso` _

    private def memberRealizability(tp: Type) =
        """ `Realizable` if all of `tp`'s non-strict fields have realizable types,
            a `HasProblemField` instance pointing to a bad field otherwise.
        """
        def checkField(sofar: Realizability, fld: SingleDenotation): Realizability =
            sofar `andAlso` local:
                if (checkedFields.contains(fld.symbol) or fld.symbol.isOneOf(Private | Mutable | Lazy)):
                    # if field is private it cannot be part of a visible path
                    # if field is mutable it cannot be part of a path
                    # if field is lazy or erased it does not need to be initialized when the owning object is
                    # so in all cases the field does not influence realizability of the enclosing object.
                    Realizable
                else:
                    checkedFields += fld.symbol
                    realizability(fld.info).mapError(r => new HasProblemField(fld, r))

        if sourceVersion.isAtLeast(future):
            # check fields only from version 3.future.
            # Reason: An embedded field could well be nullable, which means it
            # should not be part of a path and need not be checked; but we cannot recognize
            # this situation until we have a typesystem that tracks nullability.
            tp.fields.foldLeft(Realizable: Realizability)(checkField)
        else: Realizable
