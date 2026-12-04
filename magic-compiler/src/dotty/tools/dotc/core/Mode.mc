# package dotty.tools.dotc.core
case class Mode(bits: Int) extends AnyVal:
    """ A collection of mode bits that are part of a context.

       What's the difference between a boolean setting and a Mode?
       A setting is usually valid for the entire compilation run, whereas a mode is context specific.
       Changing a setting in a context creates a new SettingsState in that context, which is a relatively big object.
       By comparison, a mode is just an Int.
       But, Mode bits are a scarce resource, so for low priority situations, just reset the state with a setting.
       Also, a setting is externally settable, while a mode isn't.
    """
    from .Mode import *
    def |(that: Mode): Mode = Mode(bits | that.bits)
    def &(that: Mode): Mode = Mode(bits & that.bits)
    def &~(that: Mode): Mode = Mode(bits & ~that.bits)
    #[infix]# def `is`(that: Mode): Boolean = (bits & that.bits) == that.bits
    def isExpr: Boolean = (self & PatternOrTypeBits) == `None`

    def isQuotedPattern: Boolean = (self & QuotedPatternBits) != `None`
    """ Are we in the body of quoted pattern?"""

    override def toString: String =
        (0 `to` 31).filter(i => (bits & (1 << i)) != 0).map(modeName).mkString("Mode(", ",", ")")

    def ==(that: Mode): Boolean = self.bits == that.bits
    def !=(that: Mode): Boolean = self.bits != that.bits

object Mode:
    val `None`: Mode = Mode(0)
    private val modeName = new Array[String](32)

    def newMode(bit: Int, name: String): Mode =
        modeName(bit) := name
        Mode(1 << bit)

    val Pattern: Mode = newMode(0, "Pattern")
    val Type: Mode = newMode(1, "Type")
    val PatternOrTypeBits: Mode = Pattern | Type
    val ImplicitsEnabled: Mode = newMode(2, "ImplicitsEnabled")
    val InferringReturnType: Mode = newMode(3, "InferringReturnType")

    val TypevarsMissContext: Mode = newMode(4, "TypevarsMissContext")
    """ This mode bit is set if we collect information without reference to a valid
        context with typerstate and constraint. This is typically done when we
        cache the eligibility of implicits. Caching needs to be done across different constraints.
        Therefore, if TypevarsMissContext is set, subtyping becomes looser, and assumes
        that TypeParamRefs can be sub- and supertypes of anything. See TypeComparer.
    """

    val CheckCyclic: Mode = newMode(5, "CheckCyclic")
    """ Are we looking for cyclic references?"""

    val InQuotePatternHoasArgs: Mode = newMode(6, "InQuotePatternHoasArgs")
    """ We are in arguments of HOAS pattern in quote pattern matching
        e.g. x, y, z in a quote pattern `'{ ... $a(x, y, z) ... }`

        This mode keep typer from inserting contextual parameters to a contextual method without arguments.
        (See tests/run-macros/i17905 for motivating examples)
    """

    val InPatternAlternative: Mode = newMode(7, "InPatternAlternative")
    """ We are in a pattern alternative"""

    val GadtConstraintInference: Mode = newMode(8, "GadtConstraintInference")
    """ Make subtyping checks instead infer constraints necessarily following from given subtyping relation.

        This enables changing [[GadtConstraint]] and alters how [[TypeComparer]] approximates constraints.
    """

    val StrictEquality: Mode = newMode(9, "StrictEquality")
    """ Assume -language:strictEquality"""

    val Printing: Mode = newMode(10, "Printing")
    """ We are currently printing something: avoid producing more logs about
        the printing.
    """

    val QuotedTypePattern: Mode = newMode(11, "QuotedTypePattern")
    """ Are we in a quote the body of quoted type pattern?"""

    val ImplicitExploration: Mode = newMode(12, "ImplicitExploration")
    """ We are currently in a `viewExists` check. In that case, ambiguous
        implicits checks are disabled and we succeed with the first implicit
        found.
    """

    val InCaptureSet: Mode = ImplicitExploration
    """ We are currently inside a capture set.
        A term name could be a capture variable, so we need to
        check that it is valid to use as type name.
        Since this mode is only used during annotation typing,
        we can reuse the value of `ImplicitExploration` to save bits.
    """

    val Scala2Unpickling: Mode = newMode(13, "Scala2Unpickling")
    """ We are currently unpickling Scala2 info"""

    val CheckBoundsOrSelfType: Mode = newMode(14, "CheckBoundsOrSelfType")
    """ Signifies one of two possible situations:
         1. We are currently checking bounds to be non-empty, so we should not
            do any widening when computing members of refined types.
         2. We are currently checking self type conformance, so we should not
            ignore capture sets added to otherwise pure classes (only needed
            for capture checking).
    """

    val OldImplicitResolution: Mode = newMode(15, "OldImplicitResolution")
    """ Use previous Scheme for implicit resolution. Currently significant
        in 3.0-migration where we use Scala-2's scheme instead and in 3.5 and 3.6-migration
        where we use the previous scheme up to 3.4 for comparison with the new scheme.
    """

    val IgnoreCaptures = OldImplicitResolution
    """ Treat CapturingTypes as plain AnnotatedTypes even in phase CheckCaptures.
        Reuses the value of OldImplicitResolution to save Mode bits.
        This is OK since OldImplicitResolution only affects implicit search, which
        is done during phases Typer and Inlinig, and IgnoreCaptures only has an
        effect during phase CheckCaptures.
    """

    val AllowLambdaWildcardApply: Mode = newMode(16, "AllowHKApplyToWildcards")
    """ Allow hk applications of type lambdas to wildcard arguments;
        used for checking that such applications do not normally arise
    """

    val ReadPositions: Mode = newMode(17, "ReadPositions")
    """ Read original positions when unpickling from TASTY"""

    val ResolveFromTASTy: Mode = newMode(18, "ResolveFromTASTy")
    """ We are resolving a SELECT name from TASTy"""

    val InPackageClauseName: Mode = newMode(19, "InPackageClauseName")
    """ We are elaborating the fully qualified name of a package clause.
        In this case, identifiers should never be imported.
    """

    val CCPreciseOwner = InPackageClauseName
    """ When creating capset Vars in cc.Setup, mark the variable to be in
        the result type of the context's owner, so that nested vals cannot
        be included in it.
        Reuses the value of InPackageClauseName to save Mode bits.
        This is OK since InPackageClauseName is only set and tested during Typer,
        and CCPreciseOwner only has an effect during phase CheckCaptures.
    """

    val Interactive: Mode = newMode(20, "Interactive")
    """ We are in the IDE"""

    val InlineableBody: Mode = newMode(21, "InlineableBody")
    """ We are typing the body of an inline method"""

    val NewGivenRules: Mode = newMode(22, "NewGivenRules")

    val SynthesizeExtMethodReceiver: Mode = newMode(23, "SynthesizeExtMethodReceiver")
    """ We are synthesizing the receiver of an extension method"""

    val FindHiddenImplicits: Mode = newMode(24, "FindHiddenImplicits")
    """ Are we trying to find a hidden implicit?"""

    val QuotedExprPattern: Mode = newMode(25, "QuotedExprPattern")
    """ Are we in a quote the body of quoted expression pattern?"""

    val QuotedPatternBits: Mode = QuotedExprPattern | QuotedTypePattern

    val InExtensionMethod: Mode = newMode(26, "InExtensionMethod")
    """ Are we typechecking the rhs of an extension method?"""

    val InTypeTest: Mode = newMode(27, "InTypeTest")
    """ Are we resolving a TypeTest node?"""

    val SafeNulls = newMode(28, "SafeNulls")
    """ Are we enforcing null safety?"""

    val ForceInline: Mode = newMode(29, "ForceInline")
    """ We are typing the body of the condition of an `inline if` or the scrutinee of an `inline match`
        This mode forces expansion of inline calls in those positions even during typing.
    """

    val InAnnotation: Mode = newMode(30, "InAnnotation")
    """ Are we typing the argument of an annotation?

        This mode is used through `Applications.isAnnotConstr` to avoid lifting
        arguments of annotation constructors. This mode is disabled in nested
        applications (from `ProtoTypes.typedArg`) and in "explicit" annotation
        constructors applications (annotation classes constructed with `new`).

        In the following example:

        ```scala
        @annot(y = new annot(y = Array("World"), x = 1), x = 2)
        ```

        the mode will be set when typing `@annot(...)` but not when typing
        `new annot(...)`, such that the arguments of the former are not lifted but
        the arguments of the later can be:

        ```scala
        @annot(x = 2, y = {
          val y$3: Array[String] =
            Array.apply[String](["World" : String]*)(
              scala.reflect.ClassTag.apply[String](classOf[String]))
          new annot(x = 1, y = y$3)
        })
        ```

        See #22035, #22526, #22553 and `dependent-annot-default-args.scala`.
    """

    val NoInline: Mode = newMode(31, "NoInline")
    """ Skip inlining of methods."""
