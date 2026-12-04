# package dotty.tools.dotc
# package core
from scala.annotation import tailrec
from .Names import *
from .Types import *
from .Contexts import *
from .StdNames import *
from .Decorators import *
from .TypeErasure import sigName
from .Signature import *

case class Signature(paramsSig: List[ParamSig], resSig: TypeName):
    """ The signature of a denotation.

        Same-named denotations with different signatures are considered to be
        overloads, see `SingleDenotation#matches` for more details.

        A _method signature_ (a value of type `Signature`, excluding `NotAMethod`
        and `OverloadedSignature`) is composed of a list of _parameter signatures_,
        plus a _type signature_ for the final result type.

        A _parameter signature_ (a value of type `ParamSig`) is either an integer,
        representing the number of type parameters in a type parameter section, or
        the _type signature_ of a term parameter.

        A _type signature_ is the fully qualified name of the type symbol of the
        type's erasure.

        For instance a definition

            def f[T, S](x: Int)(y: List[T]): S

        would have signature

            Signature(
              List(2, "scala.Int".toTypeName, "scala.collection.immutable.List".toTypeName),
              "java.lang.Object".toTypeName)

        Note that `paramsSig` has one entry for *a whole type parameter section* but
        one entry *for each term parameter* (currently, methods in Dotty can only
        have one type parameter section but this encoding leaves the door open for
        supporting multiple sections).

        The signatures of non-method types are always `NotAMethod`.

        There are three kinds of "missing" parts of signatures:

         - tpnme.EMPTY          Result type marker for NotAMethod and OverloadedSignature
         - tpnme.WILDCARD       Arises from a Wildcard or error type
         - tpnme.Uninstantiated Arises from an uninstantiated type variable
    """
    private def consistent(name1: ParamSig, name2: ParamSig) =
        """ Two names are consistent if they are the same or one of them is tpnme.Uninstantiated"""
        name1 == name2 or name1 == tpnme.Uninstantiated or name2 == tpnme.Uninstantiated

    def consistentParams(that: Signature)(using Context): Boolean =
        """ Does this signature coincide with that signature on their parameter parts?
            This is the case if all parameter signatures are _consistent_, i.e. they are either
            equal or on of them is tpnme.Uninstantiated.
        """
        @tailrec def loop(names1: List[ParamSig], names2: List[ParamSig]): Boolean =
            if (names1.isEmpty): names2.isEmpty
            else: not names2.isEmpty and consistent(names1.head, names2.head) and loop(names1.tail, names2.tail)

        loop(self.paramsSig, that.paramsSig)

    def updateWith(that: Signature): Signature =
        """ `that` signature, but keeping all corresponding parts of `this` signature."""
        def update[T <: ParamSig](name1: T, name2: T): T = if (consistent(name1, name2)): name1 else: name2
        if (self == that): self
        else if (not self.paramsSig.hasSameLengthAs(that.paramsSig)): that
        else:
            mapped =
                Signature(self.paramsSig.zipWithConserve(that.paramsSig)(update), update(self.resSig, that.resSig))

            if (mapped == self): self else: mapped

    def matchDegree(that: Signature)(using Context): MatchDegree =
        """ The degree to which this signature matches `that`.
            If parameter signatures are consistent and result types names match (i.e. they are the same
            or one is a wildcard), the result is `FullMatch`.
            If only the parameter signatures are consistent, the result is either
            `MethodNotAMethodMatch` (if one side is a method signature and the other isn't),
            or `ParamMatch`.
            If the parameters are inconsistent, the result is always `NoMatch`.
        """
        if consistentParams(that):
            if resSig == that.resSig or isWildcard(resSig) or isWildcard(that.resSig): FullMatch
            else if (self == NotAMethod) != (that == NotAMethod): MethodNotAMethodMatch
            else: ParamMatch
        else: NoMatch

    def clashes(that: Signature)(using Context): Boolean =
        """ Does this signature potentially clash with `that` ?"""
        matchDegree(that) == FullMatch

    private def isWildcard(name: TypeName) = name == tpnme.WILDCARD

    def prependTermParams(params: List[Type], sourceLanguage: SourceLanguage)(using Context): Signature =
        """ Construct a signature by prepending the signature names of the given `params`
            to the parameter part of this signature.

            Like Signature#apply, the result is only cacheable if `isUnderDefined == false`.
        """
        Signature(params.map(p => sigName(p, sourceLanguage)) ::: paramsSig, resSig)

    def prependTypeParams(typeParamSigsSectionLength: Int)(using Context): Signature =
        """ Construct a signature by prepending the length of a type parameter section
            to the parameter part of this signature.

            Like Signature#apply, the result is only cacheable if `isUnderDefined == false`.
        """
        Signature(typeParamSigsSectionLength :: paramsSig, resSig)

    def isUnderDefined(using Context): Boolean =
        """ A signature is under-defined if its paramsSig part contains at least one
            `tpnme.Uninstantiated`. Under-defined signatures arise when taking a signature
            of a type that still contains uninstantiated type variables.
        """
        paramsSig.contains(tpnme.Uninstantiated) or resSig == tpnme.Uninstantiated

object Signature:
    type ParamSig = TypeName | Int
    """ A parameter signature, see the documentation of `Signature` for more information."""

    # Erasure means that our Ints will be boxed, but Integer#valueOf caches
    # small values, so the performance hit should be minimal.

    enum MatchDegree:
        case NoMatch
        """ The signatures are unrelated."""

        case ParamMatch
        """ The parameter signatures are equivalent."""

        case MethodNotAMethodMatch
        """ Both signatures have no parameters, one is a method and the other isn't.

            @see NotAMethod
        """

        case FullMatch
        """ The parameter and result type signatures are equivalent."""

    from MatchDegree export *

    val NotAMethod: Signature = Signature(List(), EmptyTypeName)
    """ The signature of everything that's not a method, i.e. that has
        a type different from PolyType or MethodType.
    """

    val OverloadedSignature: Signature = Signature(List(tpnme.OVERLOADED), EmptyTypeName)
    """ The signature of an overloaded denotation."""

    def apply(resultType: Type, sourceLanguage: SourceLanguage)(using Context): Signature =
        """ The signature of a method with no parameters and result type `resultType`.

            The resulting value is only cacheable if `isUnderDefined == false`,
            otherwise the signature will change once the contained type variables have
            been instantiated.
        """
        assert(not resultType.isInstanceOf[ExprType])
        apply(Nil, sigName(resultType, sourceLanguage))

    val lexicographicOrdering: Ordering[Signature] =
        new Ordering[Signature]:
            val paramSigOrdering: Ordering[Signature.ParamSig] =
                new Ordering[Signature.ParamSig]:
                    def compare(x: ParamSig, y: ParamSig): Int =  # `(x, y) match` leads to extra allocations
                        match x:
                        case (x: TypeName):
                            match y:
                            case (y: TypeName):
                                # `Ordering[TypeName]` doesn't work due to `Ordering` still being invariant
                                summon[Ordering[Name]].compare(x, y)
                            case (y: Int): 1
                        case (x: Int):
                            match y:
                            case (y: Name): -1
                            case (y: Int): x - y

            def compare(x: Signature, y: Signature): Int =
                from scala.math.Ordering.Implicits import seqOrdering
                paramsOrdering = seqOrdering(using paramSigOrdering).compare(x.paramsSig, y.paramsSig)
                if (paramsOrdering != 0): paramsOrdering else: summon[Ordering[Name]].compare(x.resSig, y.resSig)
