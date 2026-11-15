# package dotty.tools.dotc.config
object Config:
    inline val cacheMembersNamed = True
    inline val cacheAsSeenFrom = True
    inline val cacheMemberNames = True
    inline val cacheImplicitScopes = True
    inline val cacheMatchReduced = True

    inline val reuseOwnerContexts = True
    """ If true, the `runWithOwner` operation uses a re-usable context,
        similar to explore. This requires that the context does not escape
        the call. If false, `runWithOwner` runs its operation argument
        in a fresh context.
    """

    inline val checkCacheMembersNamed = False

    inline val checkConstraintsNonCyclic = False
    """ When updating a constraint bound, check that the constrained parameter
        does not appear at the top-level of either of its bounds.
    """

    inline val checkConstraintDeps = False
    """ Check that reverse dependencies in constraints are correct and complete.
        Can also be enabled using -Ycheck-constraint-deps.
    """

    inline val checkConstraintsSatisfiable = False
    """ Check that each constraint resulting from a subtype test
        is satisfiable. Also check that a type variable instantiation
        satisfies its constraints.
        Note that this can fail when bad bounds are in scope, like in
        tests/neg/i4721a.scala.
    """

    inline val checkConstraintsPropagated = False
    """ Check that each constraint is fully propagated. i.e.
        If P <: Q then the upper bound of P is a subtype of the upper bound of Q
        and the lower bound of Q is a subtype of the lower bound of P.
    """

    inline val checkNoWildcardsInConstraint = False
    """ Check that constraint bounds do not contain wildcard types"""

    inline val checkConsistentVars = False
    """ If a constraint is over a type lambda `tl` and `tvar` is one of
        the type variables associated with `tl` in the constraint, check
        that the origin of `tvar` is a parameter of `tl`.
    """

    inline val debugCheckConstraintsClosed = False
    """ Check that constraints of globally committable typer states are closed.
        NOTE: When enabled, the check can cause CyclicReference errors because
        it traverses all elements of a type. Such failures were observed when
        compiling all of dotty together (source seems to be in GenBCode which
        accesses javac's settings.)

        It is recommended to turn this option on only when chasing down
        a TypeParamRef instantiation error. See comment in Types.TypeVar.instantiate.
    """

    inline val checkNoSkolemsInInfo = False
    """ Check that no type appearing as the info of a SymDenotation contains
        skolem types.
    """

    inline val checkTypeComparerReset = False
    """ Check that re-used type comparers are in their initialization state"""

    inline val failOnInstantiationToNothing = False
    """ Type comparer will fail with an assert if the upper bound
        of a constrained parameter becomes Nothing. This should be turned
        on only for specific debugging as normally instantiation to Nothing
        is not an error condition.
    """

    inline val checkPositions = True
    """ Check positions for consistency after parsing"""

    inline val checkTreesConsistent = False
    """ Check that typed trees don't point to untyped ones"""

    inline val traceDeepSubTypeRecursions = False
    """ Show subtype traces for all deep subtype recursions"""

    inline val verboseExplainSubtype = False
    """ When explaining subtypes and this flag is set, also show the classes of the compared types."""

    inline val fastPathForRefinedSubtype = True
    """ If this flag is set, take the fast path when comparing same-named type-aliases and types"""

    inline val alignArgsInAnd = True
    """ If this flag is set, and we compute `T1[X1]` & `T2[X2]` as a new
        upper bound of a constrained parameter, try to align the arguments by computing
        `S1 =:= S2` (which might instantiate type parameters).
        This rule is contentious because it cuts the constraint set.

        For more info, see the comment in `TypeComparer#glbArgs`.
    """

    inline val checkHKApplications = False
    """ If this flag is set, higher-kinded applications are checked for validity"""

    inline val checkMethodTypes = False
    """ If this flag is set, method types are checked for valid parameter references"""

    inline val checkTypeRefCycles = False
    """ If this flag is set, it is checked that TypeRefs don't refer directly
        to themselves.
    """

    inline val checkUnreportedErrors = False
    """ If this flag is set, we check that types assigned to trees are error types only
        if some error was already reported. There are complicicated scenarios where this
        is not true. An example is TestNonCyclic in posTwice. If we remove the
        first (unused) import `import dotty.tools.dotc.core.Types.Type` in `CompilationUnit`,
        we end up assigning a CyclicReference error type to an import expression `annotation`
        before the cyclic reference is reported. What happens is that the error was reported
        as a result of a completion in a not-yet committed typerstate. So we cannot enforce
        this in all circumstances. But since it is almost always true it is useful to
        keep the Config option for debugging.
    """

    inline val checkTypeParamRefs = False
    """ If this flag is set, it is checked that class type parameters are
        only references with NoPrefix or ThisTypes as prefixes. This option
        is usually disabled, because there are still some legitimate cases where
        this can arise (e.g. for pos/Map.scala, in LambdaType.integrate).
    """

    inline val summarizeDepth = 2
    """ The recursion depth for showing a summarized string"""

    inline val checkLambdaVariance = False
    """ Check that variances of lambda arguments match the
        variance of the underlying lambda class.
    """

    inline val checkUnerased = False
    """ Check that certain types cannot be created in erasedTypes phases.
        Note: Turning this option on will get some false negatives, since it is
        possible that And/Or types are still created during erasure as the result
        of some operation on an existing type.
    """

    inline val checkAtomsComparisons = False
    """ Check that atoms-based comparisons match regular comparisons that do not
        take atoms into account. The two have to give the same results, since
        atoms comparison is intended to be just an optimization.
    """

    inline val splitProjections = False
    """ In `derivedSelect`, rewrite

            (S & T)#A  -->  S#A & T#A
            (S | T)#A  -->  S#A | T#A

        Not sure whether this is useful. Preliminary measurements show a slowdown of about
        7% for the build when this option is enabled.
    """

    inline val simplifyApplications = True
    """ If this flag is on, always rewrite an application `S[Ts]` where `S` is an alias for
        `[Xs] -> U` to `[Xs := Ts]U`.
        Turning this flag on was observed to give a ~6% speedup on the JUnit test suite.
    """

    inline val defaultIndent = True
    """ Assume -indent by default"""

    inline val showCompletions = False
    """ If set, prints a trace of all symbol completions"""

    inline val showConstraintDeps = True
    """ If set, show variable/variable reverse dependencies when printing constraints."""

    inline val flattenContextFunctionResults = True
    """ If set, method results that are context functions are flattened by adding
        the parameters of the context function results to the methods themselves.
        This is an optimization that reduces closure allocations.
    """

    inline val tracingEnabled = False
    """ If set, enables tracing"""

    inline val initialUniquesCapacity = 0x8000
    """ Initial capacity of the uniques HashMap."""

    inline val LogPendingUnderlyingThreshold = 50
    """ How many recursive calls to NamedType#underlying are performed before logging starts."""

    inline val LogPendingSubTypesThreshold = 50
    """ How many recursive calls to isSubType are performed before logging starts."""

    inline val LogPendingAppliedTypeParamRefsThreshold = 30
    """ How many recursive calls to compareAppliedTypeParamRef are performed before logging starts."""

    inline val LogPendingFindMemberThreshold = 9
    """ How many recursive calls to findMember are performed before logging names starts
        Note: this threshold has to be chosen carefully. Too large, and programs
        like tests/pos/IterableSelfRec go into polynomial (or even exponential?)
        compile time slowdown. Too small and normal programs will cause the compiler  to
        do inefficient operations on findMember. The current value is determined
        so that (1) IterableSelfRec still compiles in reasonable time (< 10sec) (2) Compiling
        dotty itself only causes small pending names lists to be generated (we measured
        at max 6 elements) and these lists are never searched with contains.
    """

    inline val ignoreStaleInIDE = True
    """ When in IDE, turn StaleSymbol errors into warnings instead of crashing"""

    inline val reuseSymDenotations = True
    """ If true, `Denotation#asSeenFrom` is allowed to return an existing
        `SymDenotation` instead of allocating a new `SingleDenotation` if
        the two would only differ in their `prefix` (SymDenotation always
        have `NoPrefix` as their prefix).
        This is done for performance reasons: when compiling Dotty itself this
        reduces the number of allocated denotations by ~50%.
    """

    inline val checkLevelsOnConstraints = False
    """ If `checkLevelsOnConstraints` is true, check levels of type variables
        and create fresh ones as needed when bounds are first entered into the constraint.
        If `checkLevelsOnInstantiation` is true, allow level-incorrect constraints but
        fix levels on type variable instantiation.
    """

    inline val checkLevelsOnInstantiation = True

    inline val nameSingleContextBounds = False
    """ Under x.modularity:
        If a type parameter `X` has a single context bound `X: C`, should the
        witness parameter be named `X`? This would prevent the creation of a
        context bound companion.
    """
