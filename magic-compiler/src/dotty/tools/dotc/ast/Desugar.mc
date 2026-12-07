# package dotty.tools
# package dotc
# package ast
from .core import *
from .util.Spans import *
from .Types import *
from .Contexts import *
from .Constants import *
from .Names import *
from .NameOps import *
from .Flags import *
from .Symbols import *
from .StdNames import *
from .Trees import *
from .ContextOps import *
from .Decorators import *
from .Annotations import Annotation
from .NameKinds import UniqueName, ContextBoundParamName, ContextFunctionParamName, DefaultGetterName, WildcardParamName
from .typer import Namer, Checking
from .util import Chars, NoSourcePosition, Property, SourceFile, SourcePosition, SrcPos
from .config import Feature, Config
from .config.Feature import sourceVersion, migrateTo3, enabled
from .config.SourceVersion import *
from .collection import mutable
from .mutable import ListBuffer
from .reporting import *
from .reporting.messages import AnonymousInstanceCannotBeEmpty, CaseClassMissingNonImplicitParamList, CaseClassMissingParamList, EncodedPackageName, EnumerationsShouldNotBeEmpty, IllegalRedefinitionOfStandardKind, IllegalVariableInPatternAlternative, ImplicitCaseClass, ImplicitClassPrimaryConstructorArity, ModifierNotAllowedForDefinition, NamedPatternNotApplicable, ObjectMayNotHaveSelfType, TopLevelImplicitClass, TypedCaseDoesNotExplicitlyExtendTypedEnum, TypesAndTraitsCantBeImplicit
from .printing.Formatting import hl
from .config import Printers
from .parsing import Parsers
from .util.chaining import *
from .collection.immutable import BitSet
from scala.annotation import unchecked as _, *
from .internal import sharable

object desugar:
    from .untpd import *
    from .DesugarEnums import *

    val DerivingCompanion: Property.Key[SourcePosition] = Property.Key()
    """ An attachment for companion modules of classes that have a `derives` clause.
        The position value indicates the start position of the template of the
        deriving class.
    """

    val CheckIrrefutable: Property.Key[MatchCheck] = Property.StickyKey()
    """ An attachment for match expressions generated from a PatDef or GenFrom.
        Value of key == one of IrrefutablePatDef, IrrefutableGenFrom
    """

    val MultiLineInfix: Property.Key[Unit] = Property.StickyKey()
    """ A multi-line infix operation with the infix operator starting a new line.
        Used for explaining potential errors.
    """

    val UntupledParam: Property.Key[Unit] = Property.StickyKey()
    """ An attachment key to indicate that a ValDef originated from parameter untupling."""

    val PatternVar: Property.Key[Unit] = Property.StickyKey()
    """ An attachment key to indicate that a ValDef originated from a pattern."""

    val ForArtifact: Property.Key[Unit] = Property.StickyKey()
    """ An attachment key for Trees originating in for-comprehension, such as tupling of assignments.
       (In practice it's also used for general pattern definitions, e.g., `val (a, _, (b, _)) = foo()`)
    """

    val ContextBoundParam: Property.Key[Unit] = Property.StickyKey()
    """ An attachment key to indicate that a ValDef is an evidence parameter
        for a context bound.
    """

    val PolyFunctionApply: Property.Key[Unit] = Property.StickyKey()
    """ Marks a poly function apply method, so that we can handle adding evidence parameters to them in a special way"""

    val TrailingForMap: Property.Key[Unit] = Property.StickyKey()
    """ An attachment key to indicate that an Apply is created as a last `map`
        call in a for-comprehension.
    """

    val TuplingMigrationForMap: Property.Key[Unit] = Property.StickyKey()
    """ An attachment key to indicate that an Apply (`map` or `flatMap`)
        in a for-comprehension has a nested tupling operation that no longer
        generates an extra `map` call. That call would select the other overload
        of `Map#map` and change the result to `List`. `DropForMap` warns about it.
    """

    val WasTypedInfix: Property.Key[Unit] = Property.StickyKey()

    enum MatchCheck:
        """ What static check should be applied to a Match?"""
        case `None`, Exhaustive, IrrefutablePatDef, IrrefutableGenFrom

    def isRetractableCaseClassMethodName(name: Name)(using Context): Boolean =
        """ Is `name` the name of a method that can be invalidated as a compiler-generated
            case class method if it clashes with a user-defined method?
        """
        match name:
        case nme.apply | nme.unapply | nme.unapplySeq | nme.copy: True
        case DefaultGetterName(nme.copy, _): True
        case _: False

    def isDesugaredCaseClassMethodName(name: Name)(using Context): Boolean =
        """ Is `name` the name of a method that is added unconditionally to case classes?"""
        isRetractableCaseClassMethodName(name) or name.isSelectorName

    private val NoApplyNeededFlags = NamerOps.NoConstructorProxyNeededFlags &~ Case

    def needsApply(cdef: TypeDef)(using Context): Boolean =
        (cdef.mods.`is`(Case) or ctx.compilationUnit.isMagic) and not cdef.mods.isOneOf(NoApplyNeededFlags) and not cdef.name.isAnonymousClassName
        and not cdef.mods.isEnumClass

    # ----- DerivedTypeTrees -----------------------------------

    class SetterParamTree()(using @constructorOnly src: SourceFile) extends DerivedTypeTree:
        def derivedTree(sym: Symbol)(using Context): tpd.TypeTree = tpd.TypeTree(sym.info.resultType)

    class TypeRefTree()(using @constructorOnly src: SourceFile) extends DerivedTypeTree:
        def derivedTree(sym: Symbol)(using Context): tpd.TypeTree = tpd.TypeTree(sym.typeRef)

    class TermRefTree()(using @constructorOnly src: SourceFile) extends DerivedTypeTree:
        def derivedTree(sym: Symbol)(using Context): tpd.Tree = tpd.ref(sym)

    class DerivedFromParamTree()(using @constructorOnly src: SourceFile) extends DerivedTypeTree:
        """ A type tree that computes its type from an existing parameter."""
        override def ensureCompletions(using Context): Unit =
            """ Complete the appropriate constructors so that OriginalSymbol attachments are
                pushed to DerivedTypeTrees.
            """
            def completeConstructor(sym: Symbol) =
                match sym.infoOrCompleter:
                case (completer: (_: Namer).ClassCompleter) if not sym.isCompleting:
                    # An example, derived from tests/run/t6385.scala
                    #
                    #     class Test():
                    #       def t1: Foo = Foo(1)
                    #     final case class Foo(value: Int)
                    #
                    # Here's the sequence of events:
                    #  * The symbol for Foo.apply is forced to complete
                    #  * The symbol for the `value` parameter of the apply method is forced to complete
                    #  * Completing that value parameter requires typing its type, which is a DerivedTypeTrees,
                    #    which only types if it has an OriginalSymbol.
                    #  * So if the case class hasn't been completed, we need (at least) its constructor to be completed
                    #
                    # Test tests/neg/i9294.scala is an example of why isCompleting is necessary.
                    # Annotations are added while completing the constructor,
                    # so the back reference to foo reaches here which re-initiates the constructor completion.
                    # So we just skip, as completion is already being triggered.
                    completer.completeConstructor(sym)
                case _: ()

            if (not ctx.owner.`is`(Package)):
                if (ctx.owner.isClass):
                    completeConstructor(ctx.owner)
                    if (ctx.owner.`is`(ModuleClass)): completeConstructor(ctx.owner.linkedClass)
                else: ensureCompletions(using ctx.outer)

        def derivedTree(sym: Symbol)(using Context): tpd.TypeTree =
            """ Return info of original symbol, where all references to siblings of the
                original symbol (i.e. sibling and original symbol have the same owner)
                are rewired to same-named parameters or accessors in the scope enclosing
                the current scope. The current scope is the scope owned by the defined symbol
                itself, that's why we have to look one scope further out. If the resulting
                type is an alias type, dealias it. This is necessary because the
                accessor of a type parameter is a private type alias that cannot be accessed
                from subclasses.
            """
            relocate =
                new TypeMap:
                    val originalOwner = sym.owner

                    def apply(tp: Type) =
                        match tp:
                        case (tp: NamedType) if tp.symbol.exists and (tp.symbol.owner is originalOwner):
                            defctx = mapCtx.outersIterator.dropWhile(_.scope is mapCtx.scope).next()
                            var local := defctx.denotNamed(tp.name).suchThat(_.isParamOrAccessor).symbol
                            if local.exists: defctx.owner.thisType.select(local).dealiasKeepAnnots
                            else:
                                def msg =
                                    em"no matching symbol for {tp.symbol.showLocated} in {defctx.owner} / {defctx.effectiveScope.toList}"

                                ErrorType(msg).assertingErrorsReported(msg)
                        case _: mapOver(tp)

            tpd.TypeTree(relocate(sym.info))

    def derivedTypeParam(tdef: TypeDef)(using Context): TypeDef =
        """ A type definition copied from `tdef` with a rhs typetree derived from it"""
        cpy.TypeDef(tdef)(rhs = DerivedFromParamTree().withSpan(tdef.rhs.span).watching(tdef))

    def derivedTypeParamWithVariance(sym: TypeSymbol)(using Context): TypeDef =
        """ A derived type definition watching `sym`"""
        variance = VarianceFlags & sym.flags
        TypeDef(sym.name, DerivedFromParamTree().watching(sym)).withFlags(TypeParam | Synthetic | variance)

    def derivedTermParam(vdef: ValDef)(using Context): ValDef =
        """ A value definition copied from `vdef` with a tpt typetree derived from it"""
        derivedTermParam(vdef, vdef.unforcedRhs)

    def derivedTermParam(vdef: ValDef, rhs: LazyTree)(using Context): ValDef =
        cpy.ValDef(vdef)(tpt = DerivedFromParamTree().withSpan(vdef.tpt.span).watching(vdef), rhs = rhs)

    # ----- Desugar methods -------------------------------------------------

    def isSetterNeeded(valDef: ValDef)(using Context): Boolean =
        """ Setter generation is needed for:
              - non-private class members
              - all trait members
              - all package object members
        """
        mods = valDef.mods
        mods.`is`(Mutable) and ctx.owner.isClass
        and (not mods.`is`(Private) or ctx.owner.`is`(Trait) or ctx.owner.isPackageObject)

    def valDef(vdef0: ValDef)(using Context): Tree =
        """ Normalize the member name and generate a setter where needed.
            ```
              var x: Int = expr
            ==>
              def x: Int = expr
              def x_=($1: <TypeTree()>): Unit = ()
            ```
        """
        val ValDef(_, tpt, rhs) as vdef = vdef0
        valName = normalizeName(vdef, tpt).asTermName
        vdef1 = cpy.ValDef(vdef)(name = valName).withMods(vdef.mods)
        if isSetterNeeded(vdef):
            setterParam = makeSyntheticParameter(tpt = SetterParamTree().watching(vdef))
            # The rhs gets filled in later, when field is generated and getter has parameters (see Memoize miniphase)
            setterRhs = if (vdef.rhs.isEmpty): EmptyTree else: syntheticUnitLiteral

            setter =
                cpy.DefDef(vdef)(name = valName.setterName, paramss = (setterParam :: Nil) :: Nil, tpt = TypeTree(defn.UnitType), rhs = setterRhs).withMods((vdef.mods | Accessor) &~ (CaseAccessor | GivenOrImplicit | Lazy | Transparent)).dropEndMarker()
            # the end marker should only appear on the getter definition

            Thicket(vdef1, setter)
        else: vdef1
    end valDef

    def mapParamss(paramss: List[ParamClause])(mapTypeParam: TypeDef => TypeDef)(mapTermParam: ValDef => ValDef)(using Context): List[ParamClause] =
        paramss.mapConserve:
            case TypeDefs(tparams): tparams.mapConserve(mapTypeParam)
            case ValDefs(vparams): vparams.mapConserve(mapTermParam)
            case _: unreachable()

    private def defDef(meth: DefDef, isPrimaryConstructor: Boolean = False)(using Context): Tree =
        """ 1. Expand context bounds to evidence params. E.g.,

                def f[T >: L <: H : B](params)
            ==>
                def f[T >: L <: H](params)(implicit evidence$0: B[T])

            2. Expand default arguments to default getters. E.g,

                def f[T: B](x: Int = 1)(y: String = x + "m") = ...
            ==>
                def f[T](x: Int)(y: String)(implicit evidence$0: B[T]) = ...
                def f$default$1[T] = 1
                def f$default$2[T](x: Int) = x + "m"
        """
        addDefaultGetters(elimContextBounds(meth, isPrimaryConstructor).asInstanceOf[DefDef])

    private def desugarContextBounds(tdef: TypeDef, evidenceBuf: ListBuffer[ValDef], evidenceFlags: FlagSet, freshName: untpd.Tree => TermName, allParamss: List[ParamClause])(using Context): TypeDef =
        """ Drop context bounds in given TypeDef, replacing them with evidence ValDefs that
            get added to a buffer.
            @param tdef          The given TypeDef
            @param evidenceBuf   The buffer to which evidence gets added. This buffer
                                 is shared between desugarings of different type parameters
                                 of the same method.
            @param evidenceFlags The flags to use for evidence definitions
            @param freshName     A function to generate fresh names for evidence definitions
            @param allParamss    If `tdef` is a type parameter, all parameters of the owning method,
                                 otherwise the empty list.
        """
        evidenceNames = ListBuffer.empty[TermName]

        def desugarRHS(rhs: Tree): Tree =
            match rhs:
            case ContextBounds(tbounds, ctxbounds):
                isMember = evidenceFlags.isAllOf(DeferredGivenFlags)
                for bound in ctxbounds:
                    val (evidenceName, spanPoint) =
                        match bound:
                        case ContextBoundTypeTree(_, _, ownName) if not ownName.isEmpty:
                            realName = ownName.stripModuleClassSuffix.lastPart
                            (ownName, bound.span.end - realName.length)  # if there is an explicitly given name, use it.
                        case _:
                            if Config.nameSingleContextBounds and not isMember and ctxbounds.tail.isEmpty and Feature.enabled(Feature.modularity):
                                (tdef.name.toTermName, bound.span.point)
                            else: (freshName(bound), bound.span.point)
                    evidenceNames += evidenceName

                    evidenceParam =
                        ValDef(evidenceName, bound, EmptyTree).withFlags(evidenceFlags).withSpan:
                            bound.span.withPoint(spanPoint)

                    evidenceParam.pushAttachment(ContextBoundParam, ())
                    evidenceBuf += evidenceParam
                tbounds
            case LambdaTypeTree(tparams, body): cpy.LambdaTypeTree(rhs)(tparams, desugarRHS(body))
            case _: rhs

        tdef1 = cpy.TypeDef(tdef)(rhs = desugarRHS(tdef.rhs))
        # Under x.modularity, if there was a context bound, and `tdef`s name as a term name is
        # neither a name of an existing parameter nor a name of generated evidence for
        # the same method, add a WitnessAnnotation with all generated evidence names to `tdef`.
        # This means a context bound proxy will be created later.
        if Feature.enabled(Feature.modularity) and evidenceNames.nonEmpty and not evidenceBuf.exists(_.name == tdef.name.toTermName) and not allParamss.nestedExists(_.name == tdef.name.toTermName):
            tdef1.withAddedAnnotation(WitnessNamesAnnot(evidenceNames.toList).withSpan(tdef.span))
        else: tdef1
    end desugarContextBounds

    def elimContextBounds(meth: Tree, isPrimaryConstructor: Boolean = False)(using Context): Tree =
        evidenceParamBuf = ListBuffer.empty[ValDef]
        var seenContextBounds: Int := 0

        def freshName(unused: Tree) =
            seenContextBounds += 1  # Start at 1 like FreshNameCreator.
            ContextBoundParamName(EmptyTermName, seenContextBounds)

        # Just like with `makeSyntheticParameter` on nameless parameters of
        # using clauses, we only need names that are unique among the
        # parameters of the method since shadowing does not affect
        # implicit resolution in Scala 3.

        def paramssNoContextBounds(paramss: List[ParamClause]): List[ParamClause] =
            iflag =
                match paramss.lastOption.flatMap(_.headOption):
                case Some(param) if param.mods.isOneOf(GivenOrImplicit): param.mods.flags & GivenOrImplicit
                case _: if Feature.sourceVersion.isAtLeast(`3.6`): Given else: Implicit

            flags = if isPrimaryConstructor: iflag | LocalParamAccessor else: iflag | Param
            mapParamss(paramss)(tparam => desugarContextBounds(tparam, evidenceParamBuf, flags, freshName, paramss)):
                identity

        match meth:
        case DefDef(_, paramss, tpt, rhs) as meth:
            newParamss = paramssNoContextBounds(paramss)
            match rhs:
            case MacroTree(call):
                cpy.DefDef(meth)(rhs = call, paramss = newParamss).withMods(meth.mods | Macro | Erased)
            case _:
                addEvidenceParams(
                    cpy.DefDef(meth)(name = normalizeName(meth, tpt).asTermName, paramss = newParamss),
                    evidenceParamBuf.toList
                )
        case PolyFunction(tparams, body) as meth:
            val PolyFunction(tparams: List[untpd.TypeDef] @unchecked, body) = (meth: @unchecked)
            val TypeDefs(tparams1) :: Nil = (paramssNoContextBounds(tparams :: Nil): @unchecked)
            cpy.PolyFunction(meth)(tparams1, insertEvidenceParams(tparams1, body, evidenceParamBuf.toList))
    end elimContextBounds

    def addDefaultGetters(meth: DefDef)(using Context): Tree =
        def takeUpTo(paramss: List[ParamClause], n: Int): List[ParamClause] =
            """ The longest prefix of parameter lists in paramss whose total number of
                ValDefs does not exceed `n`
            """
            match paramss:
            case ValDefs(vparams) :: paramss1:
                len = vparams.length
                if len <= n: vparams :: takeUpTo(paramss1, n - len) else: Nil
            case TypeDefs(tparams) :: paramss1: tparams :: takeUpTo(paramss1, n)
            case _: Nil

        def dropContextBounds(tparam: TypeDef): TypeDef =
            def dropInRhs(rhs: Tree): Tree =
                match rhs:
                case ContextBounds(tbounds, _): tbounds
                case LambdaTypeTree(tparams, body) as rhs: cpy.LambdaTypeTree(rhs)(tparams, dropInRhs(body))
                case _: rhs

            cpy.TypeDef(tparam)(rhs = dropInRhs(tparam.rhs))

        def paramssNoRHS =
            mapParamss(meth.paramss)(identity): vparam =>
                if vparam.rhs.isEmpty: vparam
                else: cpy.ValDef(vparam)(rhs = EmptyTree).withMods(vparam.mods | HasDefault)

        def getterParamss(n: Int): List[ParamClause] =
            mapParamss(takeUpTo(paramssNoRHS, n))(tparam => dropContextBounds(toMethParam(tparam, KeepAnnotations.All))): vparam =>
                toMethParam(vparam, KeepAnnotations.All, keepDefault = False)

        def defaultGetters(paramss: List[ParamClause], n: Int): List[DefDef] =
            match paramss:
            case ValDefs(vparam :: vparams) :: paramss1:
                # In Magic, the default getters of `open` and abstract methods can be
                # overridden as well
                def defaultGetter: DefDef =
                    DefDef(name = DefaultGetterName(meth.name, n), paramss = getterParamss(n), tpt = TypeTree(), rhs = vparam.rhs).withMods(Modifiers(meth.mods.flags & (AccessFlags | Synthetic | Open) | (vparam.mods.flags & Inline) | (if meth.rhs.isEmpty: Open else: EmptyFlags), meth.mods.privateWithin)).withSpan:
                        vparam.rhs.span

                rest = defaultGetters(vparams :: paramss1, n + 1)
                if vparam.rhs.isEmpty: rest else: defaultGetter :: rest
            case _ :: paramss1: #[ skip empty parameter lists and type parameters ]# defaultGetters(paramss1, n)
            case Nil: Nil

        defGetters = defaultGetters(meth.paramss, 0)
        if defGetters.isEmpty: meth else: Thicket(cpy.DefDef(meth)(paramss = paramssNoRHS) :: defGetters)
    end addDefaultGetters

    def quotedPattern(tree: untpd.Tree, expectedTpt: untpd.Tree)(using Context): untpd.Tree =
        """ Add an explicit ascription to the `expectedTpt` to every tail splice.

            - `'{ x }` -> `'{ x }`
            - `'{ $x }` -> `'{ $x: T }`
            - `'{ if (...) $x else $y }` -> `'{ if (...) ($x: T) else ($y: T) }`

            Note that the splice `$t: T` will be typed as `${t: Expr[T]}`
        """
        def adaptToExpectedTpt(tree: untpd.Tree): untpd.Tree =
            match tree:
            # Add the expected type as an ascription
            case (_: untpd.SplicePattern): untpd.Typed(tree, expectedTpt).withSpan(tree.span)
            case Typed(expr: untpd.SplicePattern, tpt):
                cpy.Typed(tree)(expr, untpd.makeAndType(tpt, expectedTpt).withSpan(tpt.span))
            # Propagate down the expected type to the leafs of the expression
            case Block(stats, expr): cpy.Block(tree)(stats, adaptToExpectedTpt(expr))
            case If(cond, thenp, elsep):
                cpy.If(tree)(cond, adaptToExpectedTpt(thenp), adaptToExpectedTpt(elsep))
            case untpd.Parens(expr): cpy.Parens(tree)(adaptToExpectedTpt(expr))
            case Match(selector, cases):
                newCases = cases.map(cdef => cpy.CaseDef(cdef)(body = adaptToExpectedTpt(cdef.body)))
                cpy.Match(tree)(selector, newCases)
            case untpd.ParsedTry(expr, handler, finalizer):
                cpy.ParsedTry(tree)(adaptToExpectedTpt(expr), adaptToExpectedTpt(handler), finalizer)
            # Tree does not need to be ascribed
            case _: tree

        adaptToExpectedTpt(tree)

    def quotedPatternTypeVariables(tree: untpd.Tree)(using Context): (List[untpd.TypeDef], untpd.Tree) =
        """ Split out the quoted pattern type variable definition from the pattern.

            Type variable definitions are all the `type t` defined at the start of a quoted pattern.
            Where name `t` is a pattern type variable name (i.e. lower case letters).

            ```
             type t1; ...; type tn; <pattern>
            ```
            is split into
            ```
             (List(<type t1>; ...; <type tn>), <pattern>)
            ```
        """
        match tree:
        case untpd.Block(stats, expr):
            val (untpdTypeVariables, otherStats) =
                stats.span:
                    case untpd.TypeDef(name, _) as tdef: not tdef.isBackquoted and name.isVarPattern
                    case _: False

            untpdCaseTypeVariables =
                untpdTypeVariables.asInstanceOf[List[untpd.TypeDef]].map(tdef => tdef.withMods(tdef.mods | Case))

            pattern = if otherStats.isEmpty: expr else: untpd.cpy.Block(tree)(otherStats, expr)
            (untpdCaseTypeVariables, pattern)
        case _: (Nil, tree)

    private def referencesName(vdef: ValDef, names: Set[TermName])(using Context): Boolean =
        vdef.tpt.existsSubTree:
            case Ident(name: TermName): names.contains(name)
            case _: False

    private def fitEvidenceParams(params: List[ValDef], methName: Name, boundNames: Set[TermName])(mparamss: List[ParamClause])(using Context): List[ParamClause] =
        """ Fit evidence `params` into the `mparamss` parameter lists, making sure
           that all parameters referencing `params` are after them.

           @param params the evidence parameters list that should fit into `mparamss`
           @param methName the name of the method that `mparamss` belongs to
           @param boundNames the names of the evidence parameters
           @param mparamss the original parameter lists of the method
           @return the parameter lists containing all parameter lists in a
           reference-correct order
        """
        match mparamss:
        case ValDefs(mparams) :: _ if mparams.exists(referencesName(_, boundNames)): params :: mparamss
        case ValDefs((mparam :: _) as mparams) :: Nil if mparam.mods.isOneOf(GivenOrImplicit):
            normParams =
                if params.head.mods.`is`(Given) != mparam.mods.`is`(Given):
                    params.map: param =>
                        normFlags = param.mods.flags &~ GivenOrImplicit | (mparam.mods.flags & (GivenOrImplicit))
                        param.withMods(param.mods.withFlags(normFlags)).showing(
                            i"adapted param {result} {result.mods.flags} for {methName}",
                            Printers.desugar
                        )
                else: params

            (normParams ++ mparams) :: Nil
        case mparams :: mparamss1: mparams :: fitEvidenceParams(params, methName, boundNames)(mparamss1)
        case Nil: params :: Nil

    private def functionsOf(paramss: List[ParamClause], rhs: Tree)(using Context): Tree =
        """ Create a chain of possibly contextual functions from the parameter lists"""
        match paramss:
        case Nil: rhs
        case ValDefs((fst :: _) as head) :: rest if fst.mods.isOneOf(GivenOrImplicit):
            paramTpts = head.map(_.tpt)
            paramNames = head.map(_.name)
            makeContextualFunction(paramTpts, Nil, paramNames, functionsOf(rest, rhs)).withSpan(rhs.span)
        case ValDefs(head) :: rest: Function(head, functionsOf(rest, rhs))
        case TypeDefs(head) :: rest: PolyFunction(head, functionsOf(rest, rhs))
        case _:
            assert(False, i"unexpected paramss {paramss}")
            EmptyTree

    private def paramsOf(fn: Function)(using Context): List[ValDef] =
        """ The parameters of a function type or literal `fn` as a value parameter clause.
            Parameters given as types are turned into synthetic parameters, and the
            parameters of a contextual function are marked as `Given`.
        """
        vparams =
            match fn.args:
            case (_: ValDef) :: _: fn.args.asInstanceOf[List[ValDef]]
            case args: args.zipWithIndex.map((arg, n) => makeSyntheticParameter(n + 1, arg))

        match fn:
        case (fn: FunctionWithMods) if fn.mods.`is`(Given): vparams.map(_.withAddedFlags(Given))
        case _: vparams

    private def insertEvidenceParams(tparams: List[TypeDef], body: Tree, params: List[ValDef])(using Context): Tree =
        """ Insert evidence parameters `params` as a context function into the body
            of a polymorphic function type or literal with type parameters `tparams`.
            If `body` is a function `(args) => res`, its parameters are treated like
            the value parameter clause of a method `def apply[tparams](args): res`, and
            the evidence parameters are fitted around them with `fitEvidenceParams`,
            where a using clause corresponds to a context function:

             - `(params) ?=> (args) => res` if `args` refers to an evidence parameter
               or one of its context bound proxies,
             - `(params, args) ?=> res` if the function is contextual,
             - `(args) => (params) ?=> res` otherwise.

            If `body` is not a function, the result is `(params) ?=> body`.
        """
        if params.isEmpty: body
        else:
            boundNames = getBoundNames(params, tparams :: Nil)
            match body:
            case Function(args, res) as fn:
                match fitEvidenceParams(params, nme.apply, boundNames)(paramsOf(fn) :: Nil).runtimeChecked:
                case merged :: Nil: cpy.Function(fn)(merged, res)  # (params, args) ?=> res
                case params1 :: params2 :: Nil:  # (params) ?=> (args) => res  # (args) => (params) ?=> res
                    if params is params1: functionsOf(params :: Nil, body)
                    else if params is params2: cpy.Function(fn)(args, functionsOf(params :: Nil, res))
                    else: assert(False, "unexpected fitted parameers")
            case _: functionsOf(params :: Nil, body)

    private def getBoundNames(params: List[ValDef], paramss: List[ParamClause])(using Context): Set[TermName] =
        """ The names of all `params`, plus a witness term name `T` for any type parameter `T`
            in `paramss` that is annotated with a WitnessName annotation.
        """
        var boundNames := params.map(_.name).toSet  # all evidence parameter + context bound proxy names
        for mparams in paramss:
            for mparam in mparams:
                match mparam:
                case (tparam: TypeDef) if tparam.mods.annotations.exists(WitnessNamesAnnot.unapply(_).isDefined):
                    boundNames += tparam.name.toTermName
                case _: ()
        boundNames

    private def addEvidenceParams(meth: DefDef, params: List[ValDef])(using Context): DefDef =
        """  Add all evidence parameters in `params` as implicit parameters to `meth`.
             The position of the added parameters is determined as follows:

               - If there is an existing parameter list that refers to one of the added
                 parameters or their future context bound proxies in one of its parameter
                 types, add the new parameters in front of the first such parameter list.
               - Otherwise, if the last parameter list consists of implicit or using parameters,
                 join the new parameters in front of this parameter list, creating one
                 parameter list (this is equivalent to Scala 2's scheme).
               - Otherwise, add the new parameter list at the end as a separate parameter clause.
        """
        if params.isEmpty: return meth
        if meth.removeAttachment(PolyFunctionApply).isDefined:
            tparams = meth.leadingTypeParams
            if ctx.mode.`is`(Mode.Type): cpy.DefDef(meth)(tpt = insertEvidenceParams(tparams, meth.tpt, params))
            else: cpy.DefDef(meth)(rhs = insertEvidenceParams(tparams, meth.rhs, params))
        else:
            boundNames = getBoundNames(params, meth.paramss)
            cpy.DefDef(meth)(paramss = fitEvidenceParams(params, meth.name, boundNames)(meth.paramss))
    end addEvidenceParams

    private def evidenceParams(meth: DefDef)(using Context): List[ValDef] =
        """ The parameters generated from the contextual bounds of `meth`, as generated by `desugar.defDef`"""
        [param for case ValDefs((vparam :: _) as vparams) in meth.paramss if vparam.mods.isOneOf(GivenOrImplicit) for param in vparams.takeWhile(_.hasAttachment(ContextBoundParam))]

    @sharable private val synthetic = Modifiers(Synthetic)

    private enum KeepAnnotations:
        """ Which annotations to keep in derived parameters"""
        case `None`, All, WitnessOnly

    private def filterAnnots(mods: Modifiers, keep: KeepAnnotations)(using Context) =
        """ Filter annotations in `mods` according to `keep`"""
        match keep:
        case KeepAnnotations.`None`: mods.withAnnotations(Nil)
        case KeepAnnotations.All: mods
        case KeepAnnotations.WitnessOnly:
            mods.withAnnotations:
                mods.annotations.filter:
                    case WitnessNamesAnnot(_): True
                    case _: False

    private def toMethParam(tparam: TypeDef, keep: KeepAnnotations)(using Context): TypeDef =
        """ Map type parameter accessor to corresponding method (i.e. constructor) parameter"""
        mods = filterAnnots(tparam.rawMods, keep)
        tparam.withMods(mods & EmptyFlags | Param)

    private def toMethParam(vparam: ValDef, keep: KeepAnnotations, keepDefault: Boolean)(using Context): ValDef =
        """ Map term parameter accessor to corresponding method (i.e. constructor) parameter"""
        mods = filterAnnots(vparam.rawMods, keep)
        hasDefault = if keepDefault: HasDefault else: EmptyFlags
        # Need to ensure that tree is duplicated since term parameters can be watched
        # and cloning a term parameter will copy its watchers to the clone, which means
        # we'd get cross-talk between the original parameter and the clone.
        ValDef(vparam.name, vparam.tpt, vparam.rhs).withSpan(vparam.span).withAttachmentsFrom(vparam).withMods:
            mods & (GivenOrImplicit | Erased | hasDefault | Tracked) | Param

    def typeDef(tdef: TypeDef)(using Context): Tree =
        """ Desugar type def (not param): Under x.modularity this can expand
            context bounds, which are expanded to evidence ValDefs. These will
            ultimately map to deferred givens.
        """
        evidenceBuf = ListBuffer.empty[ValDef]

        result =
            desugarContextBounds(
                tdef,
                evidenceBuf,
                (tdef.mods.flags.toTermFlags & AccessFlags) | Lazy | DeferredGivenFlags,
                inventGivenName,
                Nil
            )

        if tdef.mods.flags.`is`(Into, butNot = Opaque):
            report.error(ModifierNotAllowedForDefinition(Into), flagSourcePos(tdef, Into))
        if evidenceBuf.isEmpty: result else: Thicket(result :: evidenceBuf.toList)

    def classDef(cdef: TypeDef)(using Context): Tree =
        """ The expansion of a class definition. See inline comments for what is involved"""
        local:
            val Template(constr0, _, _self_, _) as impl = (cdef.rhs: @unchecked)
            className = normalizeName(cdef, impl).asTypeName
            parents = impl.parents
            val (implDerived, implUses) = impl.derived.span(not _.isInstanceOf[UseRef])
            mods = cdef.mods

            companionMods =
                mods.withFlags((mods.flags & (AccessFlags | Final)).toCommonFlags).withMods(Nil).withAnnotations:
                    Nil

            var defaultGetters: List[Tree] := Nil

            def addImplUse(mods: Modifiers, initially: Boolean): Modifiers =
                """ If there is a uses clause, collect the references with matching `initially`
                    and, if there are some, turn them to a @retains annotation and add it to `mods`.
                """
                val `uses` =
                    implUses.collect:
                        case UseRef(ref, `initially`): ref

                if `uses`.isEmpty: mods else: mods.withAddedAnnotation(makeRetainsAnnot(`uses`, tpnme.retains))

            def decompose(ddef: Tree): DefDef =
                match ddef:
                case (meth: DefDef): meth
                case Thicket((meth: DefDef) :: defaults):
                    defaultGetters := defaults
                    meth

            constr1 = decompose(defDef(impl.constr, isPrimaryConstructor = True))

            # The original type and value parameters in the constructor already have the flags
            # needed to be type members (i.e. param, and possibly also private and local unless
            # prefixed by type or val). `tparams` and `vparamss` are the type parameters that
            # go in `constr`, the constructor after desugaring.

            def isAnyVal(tree: Tree): Boolean =
                """ Does `tree' look like a reference to AnyVal? Temporary test before we have inline classes"""
                match tree:
                case Ident(tpnme.AnyVal): True
                case Select(qual, tpnme.AnyVal): isScala(qual)
                case _: False

            def isScala(tree: Tree): Boolean =
                match tree:
                case Ident(nme.scala): True
                case Select(Ident(nme.ROOTPKG), nme.scala): True
                case _: False

            def namePos = cdef.sourcePos.withSpan(cdef.nameSpan)
            isObject = mods.`is`(Module)
            isCaseClass = mods.`is`(Case) and not isObject
            isCaseObject = mods.`is`(Case) and isObject
            isEnum = mods.isEnumClass and not mods.`is`(Module)
            def isEnumCase = mods.isEnumCase
            def isNonEnumCase = not isEnumCase and (isCaseClass or isCaseObject)
            isValueClass = parents.nonEmpty and isAnyVal(parents.head)
            # This is not watertight, but `extends AnyVal` will be replaced by `inline` later.
            caseClassInScala2Library = isCaseClass and Feature.shouldBehaveAsScala2
            originalTparams = constr1.leadingTypeParams
            originalVparamss = asTermOnly(constr1.trailingParamss)
            lazy val derivedEnumParams = enumClass.typeParams.map(derivedTypeParamWithVariance)

            enumTParams =
                if isEnumCase:
                    tparamReferenced =
                        typeParamIsReferenced(enumClass.typeParams, originalTparams, originalVparamss, parents)

                    if originalTparams.isEmpty and (parents.isEmpty or tparamReferenced):
                        derivedEnumParams.map(tdef => tdef.withFlags(tdef.mods.flags | PrivateLocal))
                    else: Nil
                else: Nil

            impliedTparams = enumTParams ++ originalTparams
            if mods.`is`(Trait):
                for vparams in originalVparamss:
                    for vparam in vparams:
                        if isByNameType(vparam.tpt):
                            report.error(em"implementation restriction: traits cannot have by name parameters", vparam.srcPos)
            # Annotations on class _type_ parameters are set on the derived parameters
            # but not on the constructor parameters. The reverse is true for
            # annotations on class _value_ parameters.
            constrTparams = impliedTparams.map(toMethParam(_, KeepAnnotations.WitnessOnly))

            constrVparamss =  # ensure parameter list is non-empty
                if (originalVparamss.isEmpty):
                    if (isCaseClass): report.error(CaseClassMissingParamList(cdef), namePos)
                    ListOfNil
                else if (isCaseClass and originalVparamss.head.exists(_.mods.isOneOf(GivenOrImplicit))):
                    report.error(CaseClassMissingNonImplicitParamList(cdef), namePos)
                    ListOfNil
                else: originalVparamss.nestedMap(toMethParam(_, KeepAnnotations.All, keepDefault = True))

            derivedTparams =
                constrTparams.zipWithConserve(impliedTparams): (tparam, impliedParam) =>
                    derivedTypeParam(tparam).withAnnotations(impliedParam.mods.annotations)

            derivedVparamss =
                constrVparamss.nestedMap: vparam =>
                    derived =
                        if ctx.compilationUnit.isJava: derivedTermParam(vparam, Parsers.unimplementedExpr)
                        else: derivedTermParam(vparam)

                    derived.withAnnotations(Nil)

            consumeParamPositions =
                constrVparamss.head.zipWithIndex.collect:
                    case (param, idx) if param.mods.annotations.exists(isConsumeAnnot(_)): idx
                .to(BitSet)

            extension [T <: untpd.DefTree](t: T):
                def withConsumeIf(cond: Boolean): T =
                    if cond: t.withAddedAnnotation(makeConsumeAnnot().withSpan(t.span)).asInstanceOf[T] else: t

            constr =
                cpy.DefDef(constr1)(paramss = joinParams(constrTparams, constrVparamss)).withMods:
                    addImplUse(constr1.mods, initially = True)

            if enumTParams.nonEmpty:
                defaultGetters :=
                    defaultGetters.map:
                        case (ddef: DefDef):
                            tParams = enumTParams.map(tparam => toMethParam(tparam, KeepAnnotations.All))
                            cpy.DefDef(ddef)(paramss = joinParams(tParams, ddef.trailingParamss))
            val (normalizedBody, enumCases, enumCompanionRef) =
                # Add constructor type parameters and evidence implicit parameters
                # to auxiliary constructors; set defaultGetters as a side effect.
                def expandConstructor(tree: Tree) =
                    match tree:
                    case (ddef: DefDef) if ddef.name.isConstructorName:
                        decompose:
                            defDef:
                                addEvidenceParams(
                                    cpy.DefDef(ddef)(paramss = joinParams(constrTparams, ddef.paramss)),
                                    evidenceParams(constr1).map(toMethParam(_, KeepAnnotations.`None`, keepDefault = False))
                                )
                    case stat: stat

                # The Identifiers defined by a case
                def caseIds(tree: Tree): List[Ident] =
                    match tree:
                    case (tree: MemberDef): Ident(tree.name.toTermName) :: Nil
                    case PatDef(_, ids: List[Ident] @unchecked, _, _): ids

                stats = impl.body.map(expandConstructor)
                if (isEnum):
                    val (enumCases, enumStats) = stats.partition(DesugarEnums.isEnumCase)
                    if (enumCases.isEmpty): report.error(EnumerationsShouldNotBeEmpty(cdef), namePos)
                    else: enumCases.last.pushAttachment(DesugarEnums.DefinesEnumLookupMethods, ())
                    enumCompanionRef = TermRefTree()

                    enumImport =
                        Import(
                            enumCompanionRef,
                            enumCases.flatMap(caseIds).map(enumCase => ImportSelector(enumCase.withSpan(enumCase.span.startPos)))
                        )

                    (enumImport :: enumStats, enumCases, enumCompanionRef)
                else: (stats, Nil, EmptyTree)
            def anyRef = ref(defn.AnyRefAlias.typeRef)
            arity = constrVparamss.head.length
            val classTycon: Tree = TypeRefTree()  # watching is set at end of method

            def appliedTypeTree(tycon: Tree, args: List[Tree]) =
                (if (args.isEmpty): tycon else: AppliedTypeTree(tycon, args)).withSpan(cdef.span.startPos)

            def isHK(tparam: Tree): Boolean =
                match tparam:
                case TypeDef(_, LambdaTypeTree(tparams, body)): True
                case TypeDef(_, rhs: DerivedTypeTree): isHK(rhs.watched)
                case _: False

            def endsInRepeated(vparams: List[ValDef])(using Context): Boolean =
                """ Does this parameter list end with a repeated parameter type?"""
                vparams.nonEmpty and isRepeatedParamType(vparams.last.tpt)

            def appliedRef(tycon: Tree, tparams: List[TypeDef] = constrTparams, widenHK: Boolean = False) =
                targs =
                    tparams.traverse: tparam =>
                        yield:
                            targ = refOfDef(tparam)

                            def fullyApplied(tparam: Tree): Tree =
                                match tparam:
                                case TypeDef(_, LambdaTypeTree(tparams, body)):
                                    AppliedTypeTree(targ, tparams.map(_ => WildcardTypeBoundsTree()))
                                case TypeDef(_, rhs: DerivedTypeTree): fullyApplied(rhs.watched)
                                case _: targ

                            if (widenHK): fullyApplied(tparam) else: targ

                appliedTypeTree(tycon, targs)

            # a reference to the class type bound by `cdef`, with type parameters coming from the constructor
            classTypeRef = appliedRef(classTycon)

            # a reference to `enumClass`, with type parameters coming from the case constructor
            lazy val enumClassTypeRef =
                if (enumClass.typeParams.isEmpty): enumClassRef
                else if (originalTparams.isEmpty): appliedRef(enumClassRef)
                else:
                    report.error(TypedCaseDoesNotExplicitlyExtendTypedEnum(enumClass, cdef), cdef.srcPos.startPos)
                    appliedTypeTree(enumClassRef, constrTparams `map` (_ => anyRef))

            def withUnitClause(vparamss: List[List[ValDef]]): List[List[ValDef]] =
                """ `vparamss` with the empty parameter clause that the class constructor gets if
                    its parameters are all implicit or all given: a leading `()` before an
                    `implicit` clause, or a trailing `()` after `using` clauses.
                """
                match vparamss:
                case (vparam :: _) :: _ if vparam.mods.`is`(Implicit): Nil :: vparamss
                case _:
                    if:
                        vparamss.nonEmpty and vparamss.forall:
                            case vparam :: _: vparam.mods.`is`(Given)
                            case _: False
                    : vparamss :+ Nil
                    else: vparamss

            # new C[Ts](paramss)
            lazy val creatorExpr =
                vparamss = withUnitClause(constrVparamss)

                nu =
                    vparamss.foldLeft(makeNew(classTypeRef)): (nu, vparams) =>
                        app = Apply(nu, vparams.map(refOfDef))
                        match vparams:
                        case vparam :: _ if vparam.mods.isOneOf(GivenOrImplicit) or vparam.name.`is`(ContextBoundParamName):
                            app.setApplyKind(ApplyKind.Using)
                        case _: app

                ensureApplied(nu)

            copiedAccessFlags = if Feature.migrateTo3: EmptyFlags else: AccessFlags
            # Methods to add to a case class C[..](p1: T1, ..., pN: Tn)(moreParams)
            #     def _1: T1 = this.p1
            #     ...
            #     def _N: TN = this.pN (unless already given as valdef or parameterless defdef)
            #     def copy(p1: T1 = p1..., pN: TN = pN)(moreParams) =
            #       new C[...](p1, ..., pN)(moreParams)
            val (caseClassMeths, enumScaffolding) =
                def productElemMeths =
                    if caseClassInScala2Library: Nil
                    else:
                        caseParams = derivedVparamss.head.toArray

                        selectorNamesInBody =
                            normalizedBody.collect:
                                case (vdef: ValDef) if vdef.name.isSelectorName: vdef.name
                                case (ddef: DefDef) if ddef.name.isSelectorName and ddef.paramss.isEmpty: ddef.name

                        [DefDef(selName, Nil, caseParams(i).tpt, Select(This(EmptyTypeIdent), caseParams(i).name)).withMods(synthetic).withConsumeIf(consumeParamPositions.contains(i)) for i in List.range(0, arity) for selName = nme.selectorName(i) if (selName is not caseParams(i).name) and not selectorNamesInBody.contains(selName)]

                def enumCaseMeths =
                    if isEnumCase:
                        val (ordinal, scaffolding) = nextOrdinal(className, CaseKind.Class, definesEnumLookupMethods(cdef))
                        (ordinalMethLit(ordinal) :: Nil, scaffolding)
                    else: (Nil, Nil)

                def copyMeths =
                    hasRepeatedParam = constrVparamss.exists(endsInRepeated)
                    if (mods.`is`(Abstract) or hasRepeatedParam): Nil  # cannot have default arguments for repeated parameters, hence copy method is not issued
                    else:
                        copyFirstParams =
                            derivedVparamss.head.zipWithIndex.map: (vparam, idx) =>
                                cpy.ValDef(vparam)(rhs = refOfDef(vparam)).withConsumeIf(consumeParamPositions.contains(idx))

                        copyRestParamss = derivedVparamss.tail.nestedMap(vparam => cpy.ValDef(vparam)(rhs = EmptyTree))
                        var flags := Synthetic | constr1.mods.flags & copiedAccessFlags
                        if Feature.shouldBehaveAsScala2: flags &~= Private
                        DefDef(nme.copy, joinParams(derivedTparams, copyFirstParams :: copyRestParamss), TypeTree(), creatorExpr).withMods(Modifiers(flags, constr1.mods.privateWithin)).withConsumeIf(consumeParamPositions.nonEmpty) :: Nil

                if isCaseClass:
                    val (enumMeths, enumScaffolding) = enumCaseMeths
                    (copyMeths ::: enumMeths ::: productElemMeths, enumScaffolding)
                else: (Nil, Nil)
            var parents1 := parents
            if (isEnumCase and parents.isEmpty): parents1 := enumClassTypeRef :: Nil
            if (isNonEnumCase):
                parents1 := parents1 :+ scalaDot(str.Product.toTypeName) :+ scalaDot(nme.Serializable.toTypeName)
            if (isEnum): parents1 := parents1 :+ ref(defn.EnumClass)
            # derived type classes of non-module classes go to their companions
            val (clsDerived, companionDerived) =
                if (mods.`is`(Module)): (implDerived, Nil) else: (Nil, implDerived)

            # The desugared version of the companion object
            #     synthetic object C extends parentTpt derives class-derived { defs }
            def companionDefs(parentTpt: Tree, defs: List[Tree]) =
                mdefs =
                    moduleDef(ModuleDef(className.toTermName, Template(emptyConstructor, parentTpt :: Nil, companionDerived, EmptyValDef, defs)).withMods(companionMods | Synthetic)).withSpan(cdef.span).toList

                if (companionDerived.nonEmpty):
                    for case TypeDef(_, _) as modClsDef in mdefs:
                        modClsDef.putAttachment(DerivingCompanion, impl.srcPos.startPos)
                mdefs

            val applyMeths: List[DefDef] =
                if needsApply(cdef):
                    appMods =
                        var flags := Synthetic | constr1.mods.flags & copiedAccessFlags
                        if Feature.shouldBehaveAsScala2: flags &~= Private
                        if ctx.compilationUnit.isMagic: flags |= Inline
                        Modifiers(flags).withPrivateWithin(constr1.mods.privateWithin)

                    # The apply method has the parameter clauses of the constructor, including
                    # the empty one that `withUnitClause` adds, so that `C(...)` can be written
                    # wherever `new C(...)` can.
                    appParamss =
                        withUnitClause:
                            derivedVparamss.nestedZipWithConserve(constrVparamss): (ap, cp) =>
                                ap.withMods(ap.mods | (cp.mods.flags & HasDefault)).withConsumeIf:
                                    cp.mods.annotations.exists(isConsumeAnnot(_))

                    DefDef(nme.apply, joinParams(derivedTparams, appParamss), TypeTree(), creatorExpr).withMods(appMods) :: Nil
                else: Nil

            companionMembers = applyMeths ::: defaultGetters ::: enumCases

            # The companion object definitions, if a companion is needed, Nil otherwise.
            # companion definitions include:
            # 1. If class is a case class case class C[Ts](p1: T1, ..., pN: TN)(moreParams):
            #     def apply[Ts](p1: T1, ..., pN: TN)(moreParams) = new C[Ts](p1, ..., pN)(moreParams)  (unless C is abstract)
            #     def unapply[Ts]($1: C[Ts]) = $1        // if not repeated
            #     def unapplySeq[Ts]($1: C[Ts]) = $1     // if repeated
            # 2. The default getters of the constructor
            # The parent of the companion object of a non-parameterized case class
            #     (T11, ..., T1N) => ... => (TM1, ..., TMN) => C
            # For all other classes, the parent is AnyRef.
            companions =
                if (isCaseClass):
                    unapplyMeth =
                        def scala2LibCompatUnapplyRhs(unapplyParamName: Name) =
                            assert(
                                arity <= Definitions.MaxTupleArity,
                                "Unexpected case class with tuple larger than 22: " + cdef.show
                            )
                            match derivedVparamss.head:
                            case vparam :: Nil: Apply(scalaDot(nme.Option), Select(Ident(unapplyParamName), vparam.name))
                            case vparams:
                                tupleApply = Select(Ident(nme.scala), s"Tuple{arity}".toTermName)
                                members = vparams.map(vparam => Select(Ident(unapplyParamName), vparam.name))
                                Apply(scalaDot(nme.Option), Apply(tupleApply, members))

                        hasRepeatedParam = endsInRepeated(constrVparamss.head)
                        methName = if (hasRepeatedParam): nme.unapplySeq else: nme.unapply

                        unapplyParam =
                            makeSyntheticParameter(tpt = classTypeRef).withConsumeIf(consumeParamPositions.nonEmpty)

                        unapplyRHS =
                            if (arity == 0): Literal(Constant(True))
                            else if caseClassInScala2Library: scala2LibCompatUnapplyRhs(unapplyParam.name)
                            else: Ident(unapplyParam.name)

                        unapplyResTp = if (arity == 0): Literal(Constant(True)) else: TypeTree()
                        DefDef(methName, joinParams(derivedTparams, (unapplyParam :: Nil) :: Nil), unapplyResTp, unapplyRHS).withMods:
                            synthetic

                    toStringMeth =
                        DefDef(nme.toString_, Nil, TypeTree(), Literal(Constant(className.toString))).withMods:
                            Modifiers(Override | Synthetic)

                    companionDefs(anyRef, unapplyMeth :: toStringMeth :: companionMembers)
                else if (companionMembers.nonEmpty or companionDerived.nonEmpty or isEnum):
                    companionDefs(anyRef, companionMembers)
                else if isValueClass and not isObject: companionDefs(anyRef, Nil)
                else: Nil

            match enumCompanionRef:
            case (ref: TermRefTree):  # have the enum import watch the companion object
                val (modVal: ValDef) :: _ = (companions: @unchecked)
                ref.watching(modVal)
            case _: ()

            # For an implicit class C[Ts](p11: T11, ..., p1N: T1N) ... (pM1: TM1, .., pMN: TMN), the method
            #     synthetic implicit C[Ts](p11: T11, ..., p1N: T1N) ... (pM1: TM1, ..., pMN: TMN): C[Ts] =
            #       new C[Ts](p11, ..., p1N) ... (pM1, ..., pMN) =
            implicitWrappers =
                if (not mods.isOneOf(GivenOrImplicit)): Nil
                else if (ctx.owner.`is`(Package)):
                    report.error(TopLevelImplicitClass(cdef), cdef.srcPos)
                    Nil
                else if (mods.`is`(Trait)):
                    report.error(TypesAndTraitsCantBeImplicit(), cdef.srcPos)
                    Nil
                else if (isCaseClass):
                    report.error(ImplicitCaseClass(cdef), cdef.srcPos)
                    Nil
                else if (arity != 1 and not mods.`is`(Given)):
                    report.error(ImplicitClassPrimaryConstructorArity(), cdef.srcPos)
                    Nil
                else:
                    defParamss =
                        match constrVparamss:
                        case Nil :: paramss: paramss  # drop leading () that got inserted by class
                        # TODO: drop this once we do not silently insert empty class parameters anymore
                        case paramss: paramss

                    finalFlag = if Feature.shouldBehaveAsScala2: EmptyFlags else: Final
                    # implicit wrapper is typechecked in same scope as constructor, so
                    # we can reuse the constructor parameters; no derived params are needed.
                    DefDef(className.toTermName, joinParams(constrTparams, defParamss), classTypeRef, creatorExpr).withMods(companionMods | mods.flags.toTermFlags & (GivenOrImplicit | Inline) | finalFlag).withSpan(cdef.span) :: Nil

            self1 =
                selfType = if (_self_.tpt.isEmpty): classTypeRef else: _self_.tpt
                if (_self_.isEmpty): _self_
                else: cpy.ValDef(_self_)(tpt = selfType).withMods(_self_.mods | SelfName)

            cdef1 =
                addEnumFlags:
                    tparamAccessors =
                        impliedTparamsIt = impliedTparams.iterator
                        derivedTparams.map(_.withMods(impliedTparamsIt.next().mods))

                    caseAccessor = if (isCaseClass): CaseAccessor else: EmptyFlags

                    vparamAccessors =
                        originalVparamsIt = originalVparamss.iterator.flatten
                        match derivedVparamss:
                        case first :: rest:
                            first.map(_.withMods(originalVparamsIt.next().mods | caseAccessor)) ++ rest.flatten.map(_.withMods(originalVparamsIt.next().mods))
                        case _: Nil

                    if mods.isAllOf(Given | Inline | Transparent):
                        report.error("inline given instances cannot be transparent", cdef)
                    var classMods := if mods.`is`(Given): mods &~ (Inline | Transparent) | Synthetic else: mods
                    newBody = tparamAccessors ::: vparamAccessors ::: normalizedBody ::: caseClassMeths
                    if:
                        newBody.collect:
                            case (d: ValOrDefDef): d
                        .exists(_.mods.`is`(Tracked))
                    : classMods |= Dependent
                    cpy.TypeDef(cdef: TypeDef)(name = className, rhs = cpy.Template(impl)(constr, parents1, clsDerived, self1, newBody)).withMods:
                        addImplUse(classMods, initially = False)

            # install the watch on classTycon
            match classTycon:
            case (tycon: DerivedTypeTree): tycon.watching(cdef1)
            case _: ()
            flatTree(cdef1 :: companions ::: implicitWrappers ::: enumScaffolding)
        .showing(i"desugared: {cdef} --> {result}", Printers.desugar)

    def packageModuleDef(mdef: ModuleDef)(using Context): Tree =
        """ Expand

              package object name { body }

            to:

              package name {
                object `package` { body }
              }
        """
        impl = mdef.impl
        mods = mdef.mods
        moduleName = normalizeName(mdef, impl).asTermName
        if mods.`is`(Package):
            checkPackageName(mdef)
            PackageDef(
                Ident(moduleName),
                cpy.ModuleDef(mdef)(nme.PACKAGE, impl).withMods(mods &~ Package) :: Nil
            )
        else: mdef

    def moduleDef(mdef: ModuleDef)(using Context): Tree =
        """ Expand

              object name extends parents { self => body }

            to:

              <module> val name: name$ = New(name$)
              <module> final class name$ extends parents { self: name.type => body }
        """
        impl = mdef.impl
        mods = mdef.mods
        moduleName = normalizeName(mdef, impl).asTermName
        def isEnumCase = mods.isEnumCase
        Checking.checkWellFormedModule(mdef)
        if (mods.`is`(Package)): packageModuleDef(mdef)
        else if (isEnumCase):
            typeParamIsReferenced(enumClass.typeParams, Nil, Nil, impl.parents)
            # used to check there are no illegal references to enum's type parameters in parents
            expandEnumModule(moduleName, impl, mods, definesEnumLookupMethods(mdef), mdef.span)
        else:
            clsName = moduleName.moduleClassName
            clsRef = Ident(clsName)

            modul =
                ValDef(moduleName, clsRef, New(clsRef, Nil)).withMods(mods.toTermFlags & RetainedModuleValFlags | ModuleValCreationFlags).withSpan:
                    mdef.span.startPos

            val ValDef(selfName, selfTpt, _) = impl._self_
            selfMods = impl._self_.mods
            if (not selfTpt.isEmpty): report.error(ObjectMayNotHaveSelfType(mdef), impl._self_.srcPos)

            clsSelf =
                ValDef(selfName, SingletonTypeTree(Ident(moduleName)), impl._self_.rhs).withMods(selfMods).withSpan:
                    impl._self_.span.orElse(impl.span.startPos)

            clsTmpl = cpy.Template(impl)(_self_ = clsSelf, body = impl.body)

            cls =
                TypeDef(clsName, clsTmpl).withMods(mods.toTypeFlags & RetainedModuleClassFlags | ModuleClassCreationFlags).withEndMarker(copyFrom = mdef)
            # copy over the end marker position to the module class def

            Thicket(modul, classDef(cls).withSpan(mdef.span))

    def extMethod(mdef: DefDef, extParamss: List[ParamClause])(using Context): DefDef =
        def finish(problem: String = "", pos: SrcPos = NoSourcePosition) =
            if not problem.isEmpty: report.error(em"right-associative extension method {problem}", pos)
            extParamss ++ mdef.paramss

        def rightAssocParams =
            val (rightTyParams, paramss) = mdef.paramss.span(isTypeParamClause)  # first extract type parameters
            match paramss:
            case (ValDefs(vparam :: Nil) as rightParam) :: paramss if not vparam.mods.`is`(Given):
                # must be a single parameter without `given` flag for rassoc rewrite
                # we merge the extension parameters with the method parameters,
                # swapping the operator arguments:
                # e.g.
                #   extension [A](using B)(c: C)(using D)
                #     def %:[E](f: F)(g: G)(using H): Res = ???
                # will be encoded as
                #   def %:[A](using B)[E](f: F)(c: C)(using D)(g: G)(using H): Res = ???
                #
                # If you change the names in the clauses below, also change them in right-associative-extension-methods.md
                val (leftTyParamsAndLeadingUsing, leftParamAndTrailingUsing) =
                    extParamss.span(isUsingOrTypeParamClause)
                names = ([p.name for ps in mdef.paramss for p in ps]).toSet[Name]

                tt =
                    new untpd.UntypedTreeTraverser:
                        def traverse(tree: Tree)(using Context): Unit =
                            match tree:
                            case (tree: Ident) if names.contains(tree.name):
                                finish(s"cannot have a forward reference to {tree.name}", tree.srcPos)
                            case _: traverseChildren(tree)

                for ts in leftParamAndTrailingUsing:
                    for t in ts: tt.traverse(t)
                leftTyParamsAndLeadingUsing ::: rightTyParams ::: rightParam :: leftParamAndTrailingUsing ::: paramss
            case ValDefs(vparam :: _) :: _:
                if vparam.mods.`is`(Given):
                    # no explicit value parameters, so not an infix operator.
                    finish()
                else: finish("must start with a single parameter, consider a tupled parameter instead", mdef.srcPos)
            case _:
                # no value parameters, so not an infix operator.
                finish()

        cpy.DefDef(mdef)(name = normalizeName(mdef, mdef.tpt).asTermName, paramss = if mdef.name.isRightAssocOperatorName: rightAssocParams else: finish()).withMods:
            mdef.mods | ExtensionMethod
    end extMethod

    def extMethods(ext: ExtMethods)(using Context): Tree =
        """ Transform extension construct to list of extension methods"""
        flatTree:
            ext.methods.map:
                case (exp: Export): exp
                case (mdef: DefDef): defDef(extMethod(mdef, ext.paramss))
                case _: EmptyTree  # we ignore all the other trees. Error was reported during parsing.

    def quotedPatternTypeDef(tree: TypeDef)(using Context): TypeDef =
        """ Type pattern variables get an annotation `@patternType`.
            ```
              <mods> type t >: Low <: Hi
            ==>
              @patternType <mods> type t >: Low <: Hi
            ```
            if the type `t` has a pattern variable name.
        """
        assert(ctx.mode.isQuotedPattern)
        if tree.name.isVarPattern and not tree.isBackquoted:
            patternTypeAnnot = New(ref(defn.QuotedRuntimePatterns_patternTypeAnnot.typeRef)).withSpan(tree.span)
            mods = tree.mods.withAddedAnnotation(patternTypeAnnot)
            tree.withMods(mods)
        else if tree.name.startsWith("$") and not tree.isBackquoted:
            report.error(
                "Quoted pattern variable names starting with $ are not supported anymore.\n          |Use lower cases type pattern name instead.\n          |".stripMargin,
                tree.srcPos
            )
            tree
        else: tree

    def checkSimplePackageName(name: Name, errSpan: Span, source: SourceFile, isPackageObject: Boolean)(using Context) =
        if not ctx.isAfterTyper:
            match name:
            case (name: SimpleName) if (isPackageObject or not errSpan.isSynthetic) and name.exists(Chars.willBeEncoded):
                report.warning(EncodedPackageName(name), source.atSpan(errSpan))
            case _: ()

    def checkPackageName(mdef: ModuleDef | PackageDef)(using Context): Unit =
        def check(name: Name, errSpan: Span) =
            checkSimplePackageName(name, errSpan, mdef.source, isPackageObject = False)

        match mdef:
        case (pdef: PackageDef):
            def loop(part: RefTree): Unit =
                match part:
                case Ident(name) as part: check(name, part.span)
                case Select(qual: RefTree, name) as part:
                    check(name, part.nameSpan)
                    loop(qual)
                case _: ()

            loop(pdef.pid)
        case (mdef: ModuleDef) if mdef.mods.`is`(Package): check(mdef.name, mdef.nameSpan)
        case _: ()

    def normalizeName(mdef: MemberDef, impl: Tree)(using Context): Name =
        """ The normalized name of `mdef`. This means
             1. Check that the name does not redefine a Scala core class.
                If it does redefine, issue an error and return a mangled name instead
                of the original one.
             2. If the name is missing (this can be the case for instance definitions),
                invent one instead.
        """
        var name := mdef.name
        if (name.isEmpty): name := name.likeSpaced(inventGivenName(impl))
        def errPos = mdef.source.atSpan(mdef.nameSpan)
        if (ctx.owner == defn.ScalaPackageClass and defn.reservedScalaClassNames.contains(name.toTypeName)):
            kind = if (name.isTypeName): "class" else: "object"
            report.error(IllegalRedefinitionOfStandardKind(kind, name), errPos)
            name := name.errorName
        name

    def normalizePolyFunction(tree: PolyFunction)(using Context): PolyFunction =
        """ Strip parens and empty blocks around the body of `tree`."""
        def stripped(body: Tree): Tree =
            match body:
            case Parens(body1): stripped(body1)
            case Block(Nil, body1): stripped(body1)
            case _: body

        cpy.PolyFunction(tree)(tree.targs, stripped(tree.body)).asInstanceOf[PolyFunction]

    def makePolyFunctionType(tree: PolyFunction)(using Context): RefinedTypeTree =
        """ Desugar a `PolyFunction` to a type with the corresponding `apply` member.
            ```
              [T_1, ..., T_M] => R
            ==>
              scala.PolyFunction { def apply[T_1, ..., T_M]: R }
            ```
        """
        match (tree: @unchecked):
        case PolyFunction(tparams: List[untpd.TypeDef] @unchecked, res):
            RefinedTypeTree(ref(defn.PolyFunctionType), List(DefDef(nme.apply, tparams :: Nil, res, EmptyTree).withFlags(Synthetic).withAttachment(PolyFunctionApply, ()))).withSpan:
                tree.span

    def inventGivenName(impl: Tree)(using Context): SimpleName =
        """ Invent a name for an anonymous given of type or template `impl`."""
        str =
            match impl:
            case (impl: Template):
                if impl.parents.isEmpty:
                    report.error(AnonymousInstanceCannotBeEmpty(impl), impl.srcPos)
                    nme.ERROR.toString
                else: impl.parents.map(inventTypeName(_)).mkString("given_", "_", "")
            case (impl: Tree): "given_" ++ inventTypeName(impl)

        str.toTermName.asSimpleName

    private class NameExtractor(followArgs: Boolean) extends UntypedTreeAccumulator[String]:
        """ Extract a synthesized given name from a type tree. This is used for
            both anonymous givens and deferred givens.
            @param followArgs   if true include argument types in the name
        """
        private def extractArgs(args: List[Tree])(using Context): String =
            args.map(argNameExtractor.apply("", _)).mkString("_")

        override def apply(x: String, tree: Tree)(using Context): String =
            if (x.isEmpty):
                match tree:
                case Select(pre, nme.CONSTRUCTOR): foldOver(x, pre)
                case (tree: RefTree): if tree.name.isTypeName: tree.name.toString else: s"{tree.name}_type"
                case (tree: TypeDef): tree.name.toString
                case (tree: AppliedTypeTree) if followArgs and tree.args.nonEmpty:
                    s"{apply(x, tree.tpt)}_{extractArgs(tree.args)}"
                case ContextBoundTypeTree(tycon, paramName, _): s"{apply(x, tycon)}_{paramName}"
                case InfixOp(left, op, right):
                    if followArgs: s"{op.name}_{extractArgs(List(left, right))}" else: op.name.toString
                case (tree: LambdaTypeTree): apply(x, tree.body)
                case (tree: Tuple): extractArgs(tree.trees)
                case (tree: Function) if tree.args.nonEmpty:
                    if followArgs: s"{extractArgs(tree.args)}_to_{apply("", tree.body)}" else: "Function"
                case _: foldOver(x, tree)
            else: x

    private val typeNameExtractor = NameExtractor(followArgs = True)
    private val argNameExtractor = NameExtractor(followArgs = False)
    private def inventTypeName(tree: Tree)(using Context): String = typeNameExtractor("", tree)

    private def definesEnumLookupMethods(ddef: DefTree): Boolean =
        """This will check if this def tree is marked to define enum lookup methods,
           this is not recommended to call more than once per tree
        """
        ddef.removeAttachment(DefinesEnumLookupMethods).isDefined

    def patDef(pdef: PatDef)(using Context): Tree =
        """     val p1, ..., pN: T = E
            ==>
                makePatDef(val p1: T1 = E); ...; makePatDef(val pN: TN = E)

                case e1, ..., eN
            ==>
                expandSimpleEnumCase([case e1]); ...; expandSimpleEnumCase([case eN])
        """
        flatTree:
            val PatDef(mods, pats, tpt, rhs) = pdef
            if mods.isEnumCase:
                def expand(id: Ident, definesLookups: Boolean) =
                    expandSimpleEnumCase(
                        id.name.asTermName,
                        mods,
                        definesLookups,
                        Span(id.span.start, id.span.end, id.span.start)
                    )

                ids = pats.asInstanceOf[List[Ident]]
                if definesEnumLookupMethods(pdef): ids.init.map(expand(_, False)) ::: expand(ids.last, True) :: Nil
                else: ids.map(expand(_, False))
            else:
                pats1 = if (tpt.isEmpty): pats else: pats `map` (Typed(_, tpt))
                pats1.map(pat => makePatDef(pdef, pat, rhs))

    def makeSelector(sel: Tree, checkMode: MatchCheck)(using Context): Tree =
        """ The selector of a match, which depends on the given `checkMode`.
            @param  sel  the original selector
            @return if `checkMode` is
                     - None              :  sel @unchecked
                     - Exhaustive        :  sel
                     - IrrefutablePatDef,
                       IrrefutableGenFrom:  sel with attachment `CheckIrrefutable -> checkMode`
        """
        from .MatchCheck import *
        match checkMode:
        case `None`: Annotated(sel, New(ref(defn.UncheckedAnnot.typeRef)))
        case Exhaustive: sel
        case IrrefutablePatDef | IrrefutableGenFrom: sel.withAttachment(CheckIrrefutable, checkMode)

    # TODO: use `pushAttachment` and investigate duplicate attachment

    def makePatDef(original: PatDef | GenAlias, pat: Tree, rhs: Tree)(using Context): Tree =
        """ Desugars `pat = rhs` where `pat` is a pattern.

            The `original` tree determines the `span` of the overall pattern def.
            `given` patterns are allowed if it is a `GenAlias` but not a `PatDef`.
            Modifiers derive from a `PatDef`, or from the pattern if it is a definition.

            Outputs simpler desugaring if possible, e.g.,
            `(a, b) = (x, y)` does not need the full generalizability of `(a, _, c) = foo()`.

            If `pat` is a variable pattern,

              val/var/lazy val p = e

            Otherwise, in case there is exactly one variable x_1 in pattern
             val/var/lazy val p = e  ==>  val/var/lazy val x_1 = (e: @unchecked) match (case p => (x_1))

             in case there are zero or more than one variables in pattern
             val/var/lazy p = e  ==>
               private[this] synthetic [lazy] val t$ = (e: @unchecked) match (case p => (x_1, ..., x_N))
                             val/var/def x_1 = t$._1
                             ...
                             val/var/def x_N = t$._N
            If the original pattern variable carries a type annotation, so does the corresponding
            ValDef or DefDef.
        """
        # First, get the modifiers from the tree, or none if the tree doesn't have any
        mods =
            match original:
            case (patDef: PatDef): patDef.mods
            case genAlias:
                match pat:
                case (defTree: DefTree): defTree.mods
                case _: Modifiers()

        span = original.span
        givenPatternsAllowed = original.isInstanceOf[GenAlias]
        # Then, check the simplest case: a single identifier bound to the RHS,
        match pat:
        case IdPattern(id, tpt):
            # with the caveat that we may need a fresh name to replace a wildcard.
            id1 = if id.name == nme.WILDCARD: cpy.Ident(id)(WildcardParamName.fresh()) else: id
            derivedValDef(span, id1, tpt, rhs, mods)
        case _:
            # Otherwise, we need a more general approach.
            # Start by listing the variables in the pattern.
            def generalGetVariables =
                getVariables(pat, b =>
                    if givenPatternsAllowed: b.name != nme.WILDCARD
                    else:
                        report.error(
                            em"{hl("given")} patterns are not allowed in a {hl("val")} definition,\n                             |please bind to an identifier and use an alias given.",
                            b
                        )
                        False
                )

            # We can optimize the lowering depending on the pattern and RHS
            enum Optimization:
                # "Simple tuple" optimization:
                # If we have a tuple LHS with a one-to-one mapping from LHS to RHS tuple elements,
                # possibly including wildcards, we can use the RHS as-is with `._1` etc. without using `match`.
                # For instance, `val (a, b, _) = (1, 2, 3)`. (but patterns like `Extract(x = y)` or `(a, (b, _))` don't work)
                # Exception:
                # This optimization doesn't work in the presence of things that can be deconstructed as tuples but aren't,
                # such as named tuples, since we would need to know the item names to access them later,
                # and we haven't run the typer yet so all we can do is syntactically check if the RHS is a non-named tuple,
                # e.g., `if x then (1, 2) else (3, 4)` is OK.
                # In this case, `variables` may contain wildcard names, which we'll ignore when destructuring.
                # (Future work: We could obtain field names for named tuple literals and use them)
                case SimpleTuple
                # "Matchable tuple" optimization:
                # Otherwise, we decompose the RHS to have just the parts we care about.
                # For instance, `val Extractor(name = x) = 42` turns into `42 match { case Extractor(name = x) => x }`,
                # and `val (a, (b, _), (_, e)) = foo()` turns into `foo() match { case (a, (b, _), (_, e)) => (a, b, e) }`.
                # If we know the RHS can be matched with a tuple pattern, even if it's a named tuple,
                # we can simplify the match we emit to not have any variable patterns and just use the type directly.
                # In this case too, `variables` may contain wildcard names.
                # Exception:
                # This optimization cannot be used in the presence of `@unchecked` or `.runtimeChecked`,
                # e.g., given `a: List[A]` and `B <: A`, `val (x: List[B @unchecked], _) = (a, 1): @unchecked` is OK,
                # but `val x: List[B @unchecked] = a: @unchecked` is not.
                # So we cannot desugar the first one into `(a, 1) match { $1 @ (_: List[B @unchecked], _) => $1 }`
                # because that loses track of the unchecked-ness.
                case MatchableTuple
                # If neither optimization applies, we do the fully general `match`.
                # (Future work: We could try to find an "extractor" for each variable in the LHS&RHS,
                #                 e.g., `(a, _, (b, _)) = (1, 2, (3, 4))` can obviously be handled without a `match`)
                case `None`

            val (opt, variables) =
                match pat:
                case TuplePattern(pats, _):
                    # We want to include wildcards for the optimizations, so we can't use `IdPattern` which excludes them
                    allVariables =
                        pats.flatMap:
                            case (id: Ident) if isVarPattern(id): Some(id, TypeTree())
                            case Typed(id: Ident, tpt) if isVarPattern(id): Some((id, tpt))
                            case _: `None`

                    if allVariables.size == pats.size:
                        def isMatchingTuple(t: Tree) =
                            match t:
                            case Tuple(elems): pats.size == elems.length and not hasNamedArg(elems)
                            case _: False

                        def mayBeUnchecked(t: Tree) =
                            match t:
                            case (_: Annotated): True  # conservatively; might be @unchecked
                            case Select(_, nme.runtimeChecked): True
                            case _: False

                        if forallResults(rhs, isMatchingTuple): (Optimization.SimpleTuple, allVariables)
                        else if not mayBeUnchecked(rhs): (Optimization.MatchableTuple, allVariables)
                        else: (Optimization.`None`, generalGetVariables)
                    else: (Optimization.`None`, generalGetVariables)
                case _: (Optimization.`None`, generalGetVariables)

            # Now that we have necessary info, define the actual RHS of the resulting assignment.
            # We attach `ForArtifact` to tupling so that linting doesn't take it as a usage of variables.
            loweredRhs =
                match opt:
                # In the simple tuple case, we use the RHS as-is.
                case Optimization.SimpleTuple: rhs
                # In the matchable tuple case, we use a pattern but replace all names in it with wildcards,
                # name the overall pattern, and use that name.
                case Optimization.MatchableTuple:
                    tmpTuple = UniqueName.fresh()
                    tupled = Ident(tmpTuple).withAttachment(ForArtifact, ())
                    caseDef = CaseDef(Bind(tmpTuple, pat), EmptyTree, tupled)
                    Match(makeSelector(rhs, MatchCheck.IrrefutablePatDef), caseDef :: Nil)
                # In the general case, we must name each individual item we want to extract.
                case Optimization.`None`:
                    ids = [Ident(n.name) for (n, _) in variables]
                    caseDef = CaseDef(pat, EmptyTree, makeTuple(ids).withAttachment(ForArtifact, ()))
                    Match(makeSelector(rhs, MatchCheck.IrrefutablePatDef), caseDef :: Nil)

            # Finally, we can return the lowered pat def.
            match variables:
            # If there are no items at all in the LHS, we don't need any assignment, unless the LHS is lazy.
            # (e.g., if we have `val (_, _) = foo()` we can lower to `foo()`,
            # but `lazy val (_, _) = foo()` cannot do that)
            # (we could special case "lazy with only wildcards" to lower to nothing,
            # but that does not seem like a common thing to do, since it's entirely pointless)
            case Nil if not mods.`is`(Lazy): loweredRhs
            # If there's a single non-wildcard variable in the LHS, lower to a single assignment.
            case (named, tpt) :: Nil: derivedValDef(span, named, tpt, loweredRhs, mods)
            # With more than one item, we need the more general case:
            # lower to one assignment for the tuple of items, and one assignment per item to extract the value.
            # e.g., for `val (a, (b, _)) = foo()` we'll get
            # `val $0 = foo() match { case (a, (b, _)) => (a, b) }; val a = $0._1; val b = $0._2`.
            case _:
                # ... except we have one more optimization up our sleeve:
                # if we're in the "simple tuple" case and the RHS is also a tuple, for `val (a, b) = (1, 2)` we can emit `val a = 1; val b = 2`.
                # We don't do this if there is laziness or any types or wildcards involved; the latter can require conversions or handling side effects.
                val (firstDef, splitRhs) =
                    match rhs:
                    case TuplePattern(elems, TypeTree()) if opt == Optimization.SimpleTuple and elems.size == variables.size and not pat.isInstanceOf[Typed] and not mods.`is`(Lazy) and variables.forall((n, _) => n.name != nme.WILDCARD):
                        (Nil, elems)
                    case _:
                        # Start with the assignment to the tuple:
                        # create a fresh name,
                        tmpName = UniqueName.fresh()
                        # make sure we mark it as "synthetic" so, e.g., the field for `class C { val (a, b) = (1, 2) }`
                        # does not leak into the API,
                        patMods = (mods & Lazy) | Synthetic | (if (ctx.owner.isClass): PrivateLocal else: EmptyFlags)

                        # when optimizing use the declared type of the tuple to preserve information
                        tupType =
                            match pat:
                            case TuplePattern(_, tpt) if opt != Optimization.`None`: tpt
                            case _: TypeTree()

                        # and define the assignment.
                        firstDef = ValDef(tmpName, tupType, loweredRhs).withSpan(pat.span.union(rhs.span)).withMods(patMods)
                        (List(firstDef), tmpName)
                # Then write each assignment, keeping in mind we need special selection if we exceed the max tuple arity
                useSelectors = variables.length <= Definitions.MaxTupleArity

                def selector(idx: Int) =
                    match splitRhs:
                    case (elems: List[Tree]): elems(idx)
                    case (tmpName: TermName) if useSelectors: Select(Ident(tmpName), nme.selectorName(idx))
                    case (tmpName: TermName): Apply(Select(Ident(tmpName), nme.apply), Literal(Constant(idx)) :: Nil)

                # and translating to a `def` or `val` as needed depending on laziness.
                restDefs =
                    variables.zipWithIndex.traverse:
                        case ((named, tpt), idx):
                            if named.name != nme.WILDCARD:
                                yield:
                                    if mods.`is`(Lazy):
                                        DefDef(named.name.asTermName, Nil, tpt, selector(idx)).withMods(mods &~ Lazy).withSpan(named.span).withAttachment(
                                            PatternVar,
                                            ()
                                        )
                                    else:
                                        valDef:
                                            ValDef(named.name.asTermName, tpt, selector(idx)).withMods(mods).withSpan(named.span).withAttachment(
                                                PatternVar,
                                                ()
                                            )

                flatTree(firstDef ++ restDefs)

    def patternVar(tree: Tree)(using Context): Bind =
        """ Expand variable identifier x to x @ _"""
        val Ident(name) = (unsplice(tree): @unchecked)
        Bind(name, Ident(nme.WILDCARD)).withSpan(tree.span)

    type MemberDefTest = PartialFunction[MemberDef, Boolean]
    """ The type of tests that check whether a MemberDef is OK for some flag.
        The test succeeds if the partial function is defined and returns true.
    """

    val legalOpaque: MemberDefTest =
        case TypeDef(_, rhs):
            def rhsOK(tree: Tree): Boolean =
                match tree:
                case (bounds: TypeBoundsTree): not bounds.alias.isEmpty
                case (_: Template) | (_: MatchTypeTree): False
                case LambdaTypeTree(_, body): rhsOK(body)
                case _: True

            rhsOK(rhs)

    val legalTracked: Context ?=> MemberDefTest =
        case ValDef(_, _, _) as valdef:
            sym = valdef.symbol
            not ctx.owner.exists or ctx.owner.isClass or ctx.owner.`is`(Case) or ctx.owner.isConstructor or valdef.mods.`is`(Param)
            or valdef.mods.`is`(ParamAccessor)

    def checkOpaqueAlias(tree: MemberDef)(using Context): MemberDef =
        def check(rhs: Tree): MemberDef =
            match rhs:
            case (bounds: TypeBoundsTree) if bounds.alias.isEmpty:
                report.error(em"opaque type must have a right-hand side", tree.srcPos)
                tree.withMods(tree.mods.withoutFlags(Opaque))
            case LambdaTypeTree(_, body): check(body)
            case _: tree

        if not tree.mods.`is`(Opaque): tree
        else:
            match tree:
            case TypeDef(_, rhs): check(rhs)
            case _: tree

    def checkModifiers(tree: Tree)(using Context): Tree =
        """ Check that modifiers are legal for the definition `tree`.
            Right now, we only check for `opaque`. TODO: Move other modifier checks here.
        """
        match tree:
        case (tree: MemberDef):
            var tested: MemberDef := tree

            def checkApplicable(flag: Flag, test: MemberDefTest): MemberDef =
                if (tested.mods.`is`(flag) and not test.applyOrElse(tree, (md: MemberDef) => False)):
                    report.error(ModifierNotAllowedForDefinition(flag), tree.srcPos)
                    tested.withMods(tested.mods.withoutFlags(flag))
                else: tested

            tested := checkOpaqueAlias(tested)
            tested := checkApplicable(Opaque, legalOpaque)
            tested := checkApplicable(Tracked, legalTracked)
            tested
        case _: tree

    def defTree(tree: Tree)(using Context): Tree =
        match checkModifiers(tree):
        case (tree: ValDef): valDef(tree)
        case (tree: TypeDef):
            if (tree.isClassDef): classDef(tree)
            else if (ctx.mode.isQuotedPattern): quotedPatternTypeDef(tree)
            else: typeDef(tree)
        case (tree: DefDef): if (tree.name.isConstructorName): tree else: defDef(tree)  # was already handled by enclosing classDef
        case (tree: ModuleDef): moduleDef(tree)
        case (tree: PatDef): patDef(tree)

    def block(tree: Block)(using Context): Block =
        """     { stats; <empty > }
            ==>
                { stats; () }
        """
        match tree.expr:
        case EmptyTree:
            cpy.Block(tree)(
                tree.stats,
                syntheticUnitLiteral.withSpan(if (tree.stats.isEmpty): tree.span else: tree.span.endPos)
            )
        case _: tree

    def binop(left: Tree, op: Ident, right: Tree, singleOperand: Boolean = False)(using Context): Apply =
        """ Translate infix operation expression

               l op r     ==>    l.op(r)  if op is left-associative
                          ==>    r.op(l)  if op is right-associative

            If `singleOperand` is true, as it is for Magic, the operand `r` (or `l` for a
            right-associative operator) is always a single argument. A tuple operand such as
            `l op (a, b)` is then passed as a tuple, instead of as two arguments.
        """
        def assignToNamedArg(arg: Tree) =
            match arg:
            case Assign(Ident(name), rhs): cpy.NamedArg(arg)(name, rhs)
            case _: arg

        def makeOp(fn: Tree, arg: Tree, selectPos: Span) =
            sel = Select(fn, op.name).withSpan(selectPos)
            if (left.sourcePos.endLine < op.sourcePos.startLine): sel.pushAttachment(MultiLineInfix, ())
            match arg:
            case Parens(arg): Apply(sel, assignToNamedArg(arg) :: Nil)
            case (_: Tuple) if singleOperand: Apply(sel, arg :: Nil)  # not an InfixTuple, so the tuple is never split into arguments
            case Tuple(args) if args.exists(_.isInstanceOf[Assign]):
                Apply(sel, args.mapConserve(assignToNamedArg))
            case Tuple(args): Apply(sel, arg :: Nil).setApplyKind(ApplyKind.InfixTuple)
            case _: Apply(sel, arg :: Nil)

        apply =
            if op.name.isRightAssocOperatorName: makeOp(right, left, Span(op.span.start, right.span.end))
            else: makeOp(left, right, Span(left.span.start, op.span.end, op.span.start))

        apply.pushAttachment(WasTypedInfix, ())
        return apply

    def throws(tpt: Tree, op: Ident, excepts: Tree)(using Context): AppliedTypeTree =
        """ Translate throws type to `runtime.$throws`.
            ```
              A throws E1 | ... | En
            ==>
              $throws[... $throws[A, E1] ... , En].
            ```
        """
        match excepts:
        case Parens(excepts1): throws(tpt, op, excepts1)
        case InfixOp(l, Ident(tpnme.raw.BAR) as bar, r): throws(throws(tpt, op, l), bar, r)
        case e: AppliedTypeTree(TypeTree(defn.throwsAlias.typeRef).withSpan(op.span), tpt :: excepts :: Nil)

    def checkWellFormedTupleElems(elems: List[Tree])(using Context): List[Tree] =
        seen = mutable.Set.empty[Name]
        for case NamedArg(name, _) as arg in elems:
            if not seen.add(name): report.error(em"Duplicate tuple element name", arg.srcPos)
            if name.startsWith("_") and name.toString.tail.toIntOption.isDefined:
                report.error(
                    em"{name} cannot be used as the name of a tuple element because it is a regular tuple selector",
                    arg.srcPos
                )
        match elems:
        case elem :: elems1:
            mismatchOpt =
                if elem.isInstanceOf[NamedArg]: elems1.find(not _.isInstanceOf[NamedArg])
                else: elems1.find(_.isInstanceOf[NamedArg])

            match mismatchOpt:
            case Some(misMatch):
                report.error(em"Illegal combination of named and unnamed tuple elements", misMatch.srcPos)
                elems.mapConserve(stripNamedArg)
            case `None`: elems
        case _: elems
    end checkWellFormedTupleElems

    def tuple(tree: Tuple, pt: Type)(using Context): Tree =
        """ Translate tuple expressions

               ()                       ==>   ()
               (t)                      ==>   t
               (t1, ..., tN)            ==>   TupleN(t1, ..., tN)
               (n1 = t1, ..., nN = tN)  ==>   NamedTuple.build[(n1, ..., nN)]()(TupleN(t1, ..., tN))
        """
        # Don't adapt pattern args in Type mode (e.g., a typed pattern such as `case _: (a: Int, b: String)`)
        modePatternNotType = (ctx.mode & Mode.PatternOrTypeBits) == Mode.Pattern

        elems =
            wfte = checkWellFormedTupleElems(tree.trees)
            if modePatternNotType: adaptPatternArgs(wfte, pt, tree.srcPos) else: wfte

        elemValues = elems.mapConserve(stripNamedArg)

        tup =
            arity = elems.length
            if arity <= Definitions.MaxTupleArity:
                def tupleTypeRef = defn.TupleType(arity).nn

                tree1 =
                    if ctx.mode `is` Mode.Type:
                        if arity == 0: TypeTree(defn.UnitType) else: AppliedTypeTree(ref(tupleTypeRef), elemValues)
                    else if arity == 0: unitLiteral
                    else: Apply(ref(tupleTypeRef.classSymbol.companionModule.termRef), elemValues)

                tree1.withSpan(tree.span)
            else: cpy.Tuple(tree)(elemValues)

        if modePatternNotType or not elems.exists(_.isInstanceOf[NamedArg]): tup
        else:
            names =
                elems.collect:
                    case NamedArg(name, arg): name

            def namesTuple =
                withModeBits(ctx.mode &~ Mode.Pattern | Mode.Type):
                    tuple(
                        Tuple(names.map(name => SingletonTypeTree(Literal(Constant(name.toString))).withSpan(tree.span))),
                        WildcardType
                    )

            if ctx.mode.`is`(Mode.Type): AppliedTypeTree(ref(defn.NamedTupleTypeRef), namesTuple :: tup :: Nil)
            else:
                Apply(
                    Apply(TypeApply(Select(ref(defn.NamedTupleModule), nme.build), #[ NamedTuple.build ]# namesTuple :: Nil), #[ ++ [(names...)] ]# Nil),
                    #[ ++ () ]# tup :: Nil
                )
            # .++ ((values...))

    def adaptPatternArgs(elems: List[Tree], pt: Type, pos: SrcPos)(using Context): List[Tree] =
        """ When desugaring a list pattern arguments `elems` adapt them and the
            expected type `pt` to each other. This means:
             - If `elems` are named pattern elements, rearrange them to match `pt`.
               This requires all names in `elems` to be also present in `pt`.
        """
        def reorderedNamedArgs(wildcardSpan: Span): List[untpd.Tree] =
            inline def isCaseClass = pt.classSymbol.`is`(CaseClass) and not defn.isTupleClass(pt.classSymbol)
            if not isCaseClass and not pt.isNamedTupleType:
                report.error(NamedPatternNotApplicable(pt), pos)
                Nil
            else:
                var selNames := pt.namedTupleElementTypes(False).map(_(0))
                if isCaseClass and selNames.isEmpty: selNames := pt.classSymbol.caseAccessors.map(_.name.asTermName)
                nameToIdx = selNames.zipWithIndex.toMap

                reordered =
                    Array.fill[untpd.Tree](selNames.length)(untpd.Ident(nme.WILDCARD).withSpan(wildcardSpan))

                for case NamedArg(name: TermName, _) as arg in elems:
                    match nameToIdx.get(name):
                    case Some(idx):
                        if reordered(idx).isInstanceOf[Ident]: reordered(idx) := arg
                        else: report.error(em"Duplicate named pattern", arg.srcPos)
                    case _: report.error(em"No element named `{name}` is defined in selector type {pt}", arg.srcPos)
                reordered.toList

        match elems:
        case (NamedArg(_, _) as first) :: _: reorderedNamedArgs(first.span.startPos)
        case _: elems
    end adaptPatternArgs

    private def isTopLevelDef(stat: Tree)(using Context): Boolean =
        match stat:
        case (_: ValDef) | (_: PatDef) | (_: DefDef) | (_: Export) | (_: ExtMethods): True
        case (stat: ModuleDef): stat.mods.isOneOf(GivenOrImplicit)
        case (stat: TypeDef): not stat.isClassDef or stat.mods.isOneOf(GivenOrImplicit)
        case _: False

    def packageObjectName(src: SourceFile): TermName =
        """ Assuming `src` contains top-level definition, returns the name that should
            be using for the package object that will wrap them.
        """
        fileName = src.name
        sourceName = fileName.take(fileName.lastIndexOf(c'.'))
        (sourceName ++ str.TOPLEVEL_SUFFIX).toTermName

    def packageDef(pdef: PackageDef)(using Context): PackageDef =
        """ Group all definitions that can't be at the toplevel in
            an object named `<source>$package` where `<source>` is the name of the source file.
            Definitions that can't be at the toplevel are:

             - all pattern, value and method definitions
             - non-class type definitions
             - implicit classes and objects
             - "companion objects" of wrapped type definitions
               (i.e. objects having the same name as a wrapped type)
        """
        checkPackageName(pdef)

        wrappedTypeNames =
            pdef.stats.collect:
                case (stat: TypeDef) if isTopLevelDef(stat): stat.name

        def inPackageObject(stat: Tree) =
            isTopLevelDef(stat) or:
                match stat:
                case (stat: ModuleDef): wrappedTypeNames.contains(stat.name.stripModuleClassSuffix.toTypeName)
                case _: False

        val (nestedStats, topStats) = pdef.stats.partition(inPackageObject)
        if (nestedStats.isEmpty): pdef
        else:
            name = packageObjectName(ctx.source)

            grouped =
                ModuleDef(name, Template(emptyConstructor, Nil, Nil, EmptyValDef, nestedStats)).withMods:
                    Modifiers(Synthetic)

            cpy.PackageDef(pdef)(pdef.pid, topStats :+ grouped)

    def makeClosure(params: ParamClause, body: Tree, tpt: Tree | Null = None, span: Span)(using Context): Block =
        """ Make closure corresponding to a function or polymorphic function literal.
            ```
                params => body
            ==>
                def $anonfun(params) = body
                Closure($anonfun)
            ```
        """
        Block(
            DefDef(nme.ANON_FUN, params :: Nil, if (tpt == None): TypeTree() else: tpt, body).withSpan(span).withMods(synthetic | Artifact),
            Closure(Nil, Ident(nme.ANON_FUN), EmptyTree).withSpan(span)
        )

    def makeCaseLambda(cases: List[CaseDef], checkMode: MatchCheck, nparams: Int = 1)(using Context): Function =
        """ Expand a pattern matching anonymous function to a function with match body.

            If `nparams` == 1, expand partial function
            ```
                 { cases }
            ==>
                 x$1 => (x$1 @unchecked?) match { cases }
            ```

            If `nparams` != 1, expand instead to
            ```
                 (x$1, ..., x$n) => (x$0, ..., x${n-1} @unchecked?) match { cases }
            ```
        """
        params = (1 `to` nparams).toList.map(makeSyntheticParameter(_))
        selector = makeTuple(params.map(p => Ident(p.name)))
        Function(params, Match(makeSelector(selector, checkMode), cases))

    def makeTupledFunction(params: List[ValDef], body: Tree, isGenericTuple: Boolean)(using Context): Tree =
        """ Map an n-ary function to a unary function.

            Map n-ary function `(x1: T1, ..., xn: Tn) => body` where n != 1 to unary function as follows:

            ```
              (x$1: (T1, ..., Tn)) => {
                val x1: T1 = x$1._1
                ...
                val xn: Tn = x$1._n
                body
              }
            ```

            or if `isGenericTuple`

            ```
              (x$1: (T1, ... Tn)) => {
                val x1: T1 = x$1.apply(0)
                ...
                val xn: Tn = x$1.apply(n-1)
                body
              }
            ```

            If some of the Ti's are absent, omit the : (T1, ..., Tn) type ascription
            in the selector.
        """
        param =
            makeSyntheticParameter(
                tpt = if params.exists(_.tpt.isEmpty): TypeTree() else: Tuple(params.map(_.tpt)),
                flags = if params.nonEmpty and params.head.mods.`is`(Given): SyntheticTermParam | Given else: SyntheticTermParam
            )

        def paramIsUsed(name: Name, body: Tree): Boolean =
            acc =
                new UntypedTreeAccumulator[Boolean]:
                    def apply(x: Boolean, t: Tree)(using Context) =
                        if x: True
                        else:
                            match t:
                            case Ident(id): id == name
                            case _: foldOver(x, t)

            acc(False, body)

        def selector(n: Int) =
            if (isGenericTuple): Apply(Select(refOfDef(param), nme.apply), Literal(Constant(n)))
            else: Select(refOfDef(param), nme.selectorName(n))

        vdefs =
            params.zipWithIndex.collect:
                case (param, idx) if param.name != nme.WILDCARD and (not param.name.`is`(WildcardParamName) or paramIsUsed(param.name, body)):
                    ValDef(param.name, param.tpt, selector(idx)).withSpan(param.span).withAttachment(UntupledParam, ())

        Function(param :: Nil, Block(vdefs, body))

    def patternsToParams(elems: List[Tree])(using Context): List[ValDef] =
        """ Convert a tuple pattern with given `elems` to a sequence of `ValDefs`,
            skipping elements that are not convertible.
        """
        def toParam(elem: Tree, tpt: Tree, span: Span): Tree =
            match elem:
            case Annotated(elem1, _): toParam(elem1, tpt, span)
            case Typed(elem1, tpt1): toParam(elem1, tpt1, span)
            case Ident(id: TermName): ValDef(id, tpt, EmptyTree).withFlags(Param).withSpan(span)
            case _: EmptyTree

        elems.map(param => toParam(param, TypeTree(), param.span)).collect:
            case (vd: ValDef): vd

    def makeContextualFunction(formalTpts: List[Tree], formalTypesOrNil: List[Type], paramNamesOrNil: List[TermName], body: Tree, augmenting: Boolean = False)(using Context): Function =
        paramNames =
            if paramNamesOrNil.nonEmpty:
                if augmenting: paramNamesOrNil.map(ContextFunctionParamName.fresh(_)) else: paramNamesOrNil
            else: List.fill(formalTpts.length)(ContextFunctionParamName.fresh())

        var params :=
            [ValDef(pname, tpt, EmptyTree).withFlags(Given | Param) for (tpt, pname) in formalTpts.lazyZip(paramNames)]

        if formalTypesOrNil.nonEmpty:
            params :=
                params.zipWithConserve(formalTypesOrNil): (param, formal) =>
                    if formal.hasAnnotation(defn.ErasedParamAnnot): param.withAddedFlags(Erased) else: param
        FunctionWithMods(params, body, Modifiers(Given))

    private def derivedValDef(originalSpan: Span, named: NameTree, tpt: Tree, rhs: Tree, mods: Modifiers)(using Context) =
        vdef =
            ValDef(named.name.asTermName, tpt, rhs).withMods(mods).withSpan(originalSpan.withPoint(named.span.start)).withAttachment(
                PatternVar,
                ()
            )

        mayNeedSetter = valDef(vdef)
        mayNeedSetter

    def apply(tree: Tree, pt: Type = NoType)(using Context): Tree =
        """ Main desugaring method"""
        def makeFor(mapName: TermName, flatMapName: TermName, enums: List[Tree], body: Tree): Tree =
            """ Create tree for for-comprehension `<for (enums) do body>` or
                 `<for (enums) yield body>` where mapName and flatMapName are chosen
                corresponding to whether this is a for-do or a for-yield.
                If betterFors are enabled, the creation performs the following rewrite rules:

                1. if betterFors is enabled:

                ```
                  for () do E  ==>  E
                ```
                    or
                ```
                  for () yield E  ==>  E
                ```

                  (Where empty for-comprehensions are excluded by the parser)

                2.

                ```
                  for (P <- G) do E   ==>   G.foreach (P => E)
                ```

                  Here and in the following (P => E) is interpreted as the function (P => E)
                  if P is a variable pattern and as the partial function { case P => E } otherwise.

                3.

                ```
                  for (P <- G) yield E  ==>  G.map (P => E)
                ```

                4.

                ```
                  for (P_1 <- G_1; P_2 <- G_2; ...) ...
                    ==>
                  G_1.flatMap (P_1 => for (P_2 <- G_2; ...) ...)
                ```

                5.

                ```
                  for (P <- G; if E; ...) ...
                    ==>
                  for (P <- G.withFilter (P => E); ...) ...
                ```

                6. For any N, if betterFors is enabled:

                ```
                  for (P <- G; P_1 = E_1; ... P_N = E_N; P1 <- G1; ...) ...
                    ==>
                  G.flatMap (P => for (P_1 = E_1; ... P_N = E_N; ...))
                ```

                7. For any N, if betterFors is enabled:

                ```
                  for (P <- G; P_1 = E_1; ... P_N = E_N) ...
                    ==>
                  G.map (P => for (P_1 = E_1; ... P_N = E_N) ...)
                ```

                8. For any N:

                ```
                  for (P <- G; P_1 = E_1; ... P_N = E_N; ...)
                    ==>
                  for (TupleN(P, P_1, ... P_N) <-
                    for (x @ P <- G) yield {
                      val x_1 @ P_1 = E_2
                      ...
                      val x_N @ P_N = E_N
                      TupleN(x, x_1, ..., x_N)
                    }; if E; ...)
                ```

                  If any of the P_i are variable patterns, the corresponding `x_i @ P_i` is not generated
                  and the variable constituting P_i is used instead of x_i

                9. For any N, if betterFors is enabled:

                ```
                  for (P_1 = E_1; ... P_N = E_N; ...)
                    ==>
                  {
                    val x_N @ P_N = E_N
                    for (...)
                  }
                ```

                @param mapName      The name to be used for maps (either map or foreach)
                @param flatMapName  The name to be used for flatMaps (either flatMap or foreach)
                @param enums        The enumerators in the for expression
                @param body         The body of the for expression
            """
            trace(i"make for {ForYield(enums, body)}", show = True):
                def makeLambda(gen: GenFrom, body: Tree): Tree =
                    """ Let `pat` be `gen`'s pattern. Make a function value `pat => body`.
                        If `pat` is a var pattern `id: T` then this gives `(id: T) => body`.
                        Otherwise this gives `{ case pat => body }`, where `pat` is checked to be
                        irrefutable if `gen`'s checkMode is GenCheckMode.Check.
                    """
                    match gen.pat:
                    case IdPattern(named, tpt) if gen.checkMode != GenCheckMode.FilterAlways:
                        Function(derivedValDef(gen.pat.span, named, tpt, EmptyTree, Modifiers(Param)) :: Nil, body)
                    case _:
                        matchCheckMode =
                            if (gen.checkMode == GenCheckMode.Check or gen.checkMode == GenCheckMode.CheckAndFilter):
                                MatchCheck.IrrefutableGenFrom
                            else: MatchCheck.`None`

                        pat =
                            gen.pat.matchWith:
                                case Tuple(pats) if pats.length > Definitions.MaxImplementedFunctionArity:
                                    # The pattern case is a tupleXXL, because we have bound > 21 variables in the comprehension.
                                    # In this case, we need to mark all the typed patterns as @unchecked, or get loads of warnings.
                                    # Cf. warn test i23164.scala
                                    Tuple:
                                        pats.map:
                                            case Bind(name, Typed(id, tpt) as tp) as t:
                                                annotated = Annotated(tpt, New(ref(defn.UncheckedAnnot.typeRef)))
                                                cpy.Bind(t)(name, cpy.Typed(tp)(id, annotated)).withMods(t.mods)
                                            case t: t
                                case _: gen.pat

                        makeCaseLambda(CaseDef(pat, EmptyTree, body) :: Nil, matchCheckMode)

                def hasGivenBind(pat: Tree): Boolean =
                    pat.existsSubTree:
                        case Bind(_, pat1) as pat: pat.mods.`is`(Given)
                        case _: False

                def isNestedGivenPattern(pat: Tree): Boolean =
                    """ Does this pattern define any given bindings"""
                    match pat:
                    case Bind(_, pat1) as pat: hasGivenBind(pat1)
                    case _: hasGivenBind(pat)

                def makeIdPat(pat: Tree): (Tree, Ident) =
                    """ If `pat` is not an Identifier, a Typed(Ident, _), or a Bind, wrap
                        it in a Bind with a fresh name. Return the transformed pattern, and the identifier
                        that refers to the bound variable for the pattern. Wildcard Binds are
                        also replaced by Binds with fresh names.
                    """
                    match pat:
                    case Bind(nme.WILDCARD, body) as pat:
                        name =
                            match body:
                            case Typed(Ident(nme.WILDCARD), tpt) if pat.mods.`is`(Given): inventGivenName(tpt)
                            case _: UniqueName.fresh()

                        (cpy.Bind(pat)(name, body).withMods(pat.mods), Ident(name))
                    case Bind(name, _): (pat, Ident(name))
                    case (id: Ident) if isVarPattern(id) and id.name != nme.WILDCARD: (id, id)
                    case Typed(id: Ident, _) if isVarPattern(id) and id.name != nme.WILDCARD: (pat, id)
                    case _:
                        name = UniqueName.fresh()
                        (Bind(name, pat), Ident(name))

                def makePatFilter(rhs: Tree, pat: Tree): Tree =
                    """ Make a pattern filter:
                        ```
                          rhs.withFilter { case pat => true case _ => false }
                        ```

                        On handling irrefutable patterns:
                        The idea is to wait until the pattern matcher sees a call

                        ```
                            xs withFilter { cases }
                        ```

                        where cases can be proven to be refutable i.e. cases would be
                        equivalent to  { case _ => true }

                        In that case, compile to

                        ```
                            xs withFilter alwaysTrue
                        ```

                        where `alwaysTrue` is a predefined function value:

                        ```
                            val alwaysTrue: Any => Boolean = true
                        ```

                        In the libraries operations can take advantage of alwaysTrue to shortcircuit the
                        withFilter call.

                        ```
                        def withFilter(f: Elem => Boolean) =
                          if (f eq alwaysTrue) this // or rather identity filter monadic applied to this
                          else real withFilter
                        ```
                    """
                    cases =
                        List(
                            CaseDef(pat, EmptyTree, Literal(Constant(True))),
                            CaseDef(Ident(nme.WILDCARD), EmptyTree, Literal(Constant(False)))
                        )

                    Apply(Select(rhs, nme.withFilter), makeCaseLambda(cases, MatchCheck.`None`))

                def isIrrefutable(pat: Tree, rhs: Tree): Boolean =
                    """ Is pattern `pat` irrefutable when matched against `rhs`?
                        We only can do a simple syntactic check here; a more refined check
                        is done later in the pattern matcher (see discussion in [makePatFilter]).
                    """
                    def matchesTuple(pats: List[Tree], rhs: Tree): Boolean =
                        match rhs:
                        case Tuple(trees): (pats `corresponds` trees)(isIrrefutable)
                        case Parens(rhs1): matchesTuple(pats, rhs1)
                        case Block(_, rhs1): matchesTuple(pats, rhs1)
                        case If(_, thenp, elsep): matchesTuple(pats, thenp) and matchesTuple(pats, elsep)
                        case Match(_, cases): cases `forall` (matchesTuple(pats, _))
                        case CaseDef(_, _, rhs1): matchesTuple(pats, rhs1)
                        case Throw(_): True
                        case _: False

                    match pat:
                    case Bind(_, pat1): isIrrefutable(pat1, rhs)
                    case Parens(pat1): isIrrefutable(pat1, rhs)
                    case Tuple(pats): matchesTuple(pats, rhs)
                    case _: isVarPattern(pat)

                def isVarBinding(pat: Tree): Boolean =
                    """ Is `pat` of the form `x`, `x T`, or `given T`? when used as the lhs of a generator,
                        these are all considered irrefutable.
                    """
                    match pat:
                    case Bind(_, pat1) as pat if pat.mods.`is`(Given): isVarBinding(pat1)
                    case IdPattern(_): True
                    case _: False

                def needsNoFilter(gen: GenFrom): Boolean =
                    match gen.checkMode:
                    case GenCheckMode.FilterAlways: False  # pattern was prefixed by `case`
                    case GenCheckMode.FilterNow | GenCheckMode.CheckAndFilter:
                        isVarBinding(gen.pat) or isIrrefutable(gen.pat, gen.expr)
                    case GenCheckMode.Check: True
                    case GenCheckMode.Ignore | GenCheckMode.Filtered: True

                def rhsSelect(gen: GenFrom, name: TermName) =
                    """ rhs.name with a pattern filter on rhs unless `pat` is irrefutable when
                        matched against `rhs`.
                    """
                    rhs = if (needsNoFilter(gen)): gen.expr else: makePatFilter(gen.expr, gen.pat)
                    Select(rhs, name)

                def deepEquals(t1: Tree, t2: Tree): Boolean =
                    match (unsplice(t1), unsplice(t2)):
                    case (Ident(n1), Ident(n2)): n1 == n2
                    case (Tuple(ts1), Tuple(ts2)): ts1.corresponds(ts2)(deepEquals)
                    case _: False

                def markTrailingMap(aply: Apply, gen: GenFrom, selectName: TermName): Unit =  # results of withFilter have the wrong type
                    if sourceVersion.enablesBetterFors and selectName == mapName and gen.checkMode != GenCheckMode.Filtered and (deepEquals(gen.pat, body) or deepEquals(body, Tuple(Nil))):
                        aply.putAttachment(TrailingForMap, ())

                extension (trees: List[Tree]):
                    inline def spanOfGenAlias() =
                        trees.span(_.isInstanceOf[GenAlias]).asInstanceOf[(List[GenAlias], List[Tree])]

                match enums:
                case Nil if sourceVersion.enablesBetterFors: body
                case (gen: GenFrom) :: Nil:
                    Apply(rhsSelect(gen, mapName), makeLambda(gen, body)).tap(markTrailingMap(_, gen, mapName))
                case (gen: GenFrom) :: ((GenFrom(_, _, _) :: _) as rest):
                    cont = makeFor(mapName, flatMapName, rest, body)
                    Apply(rhsSelect(gen, flatMapName), makeLambda(gen, cont))
                case (gen: GenFrom) :: (GenAlias(_, _) :: _ as rest):
                    val (valeqs, suffix) = rest.spanOfGenAlias()

                    # possible aliases followed by a generator or end of for, when betterFors.
                    # exclude value definitions with a given pattern (given T = x)
                    better =
                        sourceVersion.enablesBetterFors and suffix.headOption.forall(_.isInstanceOf[GenFrom])
                        and not valeqs.exists(a => isNestedGivenPattern(a.pat))

                    if better:
                        cont = makeFor(mapName, flatMapName, enums = rest, body)
                        selectName = if suffix.exists(_.isInstanceOf[GenFrom]): flatMapName else: mapName
                        app = Apply(rhsSelect(gen, selectName), makeLambda(gen, cont))
                        if valeqs.lengthIs > 1: app.withAttachment(TuplingMigrationForMap, ()) else: app
                    else:
                        pats = valeqs.map(_.pat)
                        val (defpat0, id0) = makeIdPat(gen.pat)
                        val (defpats, ids) = pats.map(makeIdPat).unzip
                        pdefs = valeqs.lazyZip(defpats).map((valeq, defpat) => makePatDef(valeq, defpat, valeq.expr))

                        rhs1 =
                            enums = GenFrom(defpat0, gen.expr, gen.checkMode) :: Nil
                            body = Block(pdefs, makeTuple(id0 :: ids).withAttachment(ForArtifact, ()))
                            makeFor(nme.map, nme.flatMap, enums, body)

                        allpats = gen.pat :: pats
                        vfrom1 = GenFrom(makeTuple(allpats), rhs1, GenCheckMode.Ignore)
                        makeFor(mapName, flatMapName, enums = vfrom1 :: suffix, body)
                case (gen: GenFrom) :: test :: rest:
                    genFrom =
                        filtered = Apply(rhsSelect(gen, nme.withFilter), makeLambda(gen, test))

                        mode =
                            from .GenCheckMode import *
                            if sourceVersion.enablesBetterFors: if gen.checkMode is FilterAlways: FilterAlways else: Filtered
                            else: Ignore

                        GenFrom(gen.pat, filtered, mode)

                    makeFor(mapName, flatMapName, genFrom :: rest, body)
                case GenAlias(_, _) :: _ as enums if sourceVersion.enablesBetterFors:
                    val (valeqs, suffix) = enums.spanOfGenAlias()

                    pdefs =
                        valeqs.map: valeq =>
                            val (defpat, _) = makeIdPat(valeq.pat)
                            makePatDef(valeq, defpat, valeq.expr)

                    Block(pdefs, makeFor(mapName, flatMapName, enums = suffix, body))
                case _: EmptyTree  #may happen for erroneous input

        # begin desugar

        # Special case for `Parens` desugaring: unlike all the desugarings below,
        # its output is not a new tree but an existing one whose position should
        # be preserved, so we shouldn't call `withPos` on it.
        match tree:
        case Parens(t): return t
        case _: ()

        desugared =
            match tree:
            case SymbolLit(str):
                Apply(ref(defn.ScalaSymbolClass.companionModule.termRef), Literal(Constant(str)) :: Nil)
            case InterpolatedString(id, segments):
                strs =
                    segments.map:
                        case (ts: Thicket): ts.trees.head
                        case t: t

                elems =
                    local:
                        segments.flatMap:
                            case (ts: Thicket): ts.trees.tail
                            case t: Nil
                    .map:
                        case Block(Nil, EmptyTree): syntheticUnitLiteral  # for s"... ${} ..."
                        case Block(Nil, expr): expr  # important for interpolated string as patterns, see i1773.scala
                        case t: t

                # This is a deliberate departure from scalac, where StringContext is not rooted (See #4732)
                Apply(Select(Apply(scalaDot(nme.StringContext), strs), id).withSpan(tree.span), elems)
            case PostfixOp(t, op):
                if (ctx.mode `is` Mode.Type) and not isBackquoted(op) and op.name == tpnme.raw.STAR:
                    if ctx.isJava: AppliedTypeTree(ref(defn.RepeatedParamType), t)
                    else:
                        Annotated(AppliedTypeTree(ref(defn.SeqType), t), New(ref(defn.RepeatedAnnot.typeRef), Nil :: Nil))
                else:
                    assert(ctx.mode.isExpr or ctx.reporter.errorsReported or ctx.mode.`is`(Mode.Interactive), ctx.mode)
                    Select(t, op.name)
            case PrefixOp(op, t):
                nspace = if (ctx.mode.`is`(Mode.Type)): tpnme else: nme
                Select(t, nspace.UNARY_PREFIX ++ op.name)
            case ForDo(enums, body): makeFor(nme.foreach, nme.foreach, enums, body) `orElse` tree
            case ForYield(enums, body): makeFor(nme.map, nme.flatMap, enums, body) `orElse` tree
            case PatDef(mods, pats, tpt, rhs) as tree:
                pats1 = if (tpt.isEmpty): pats else: pats `map` (Typed(_, tpt))
                flatTree(pats1.map(makePatDef(tree, _, rhs)))
            case (ext: ExtMethods): Block(List(ext), syntheticUnitLiteral.withSpan(ext.span))
            case CapturesAndResult(_, parent):
                assert(ctx.reporter.errorsReported)
                parent

        desugared.withSpan(tree.span)

    def makeTryCase(handlerFun: tpd.Tree)(using Context): CaseDef =
        """ Turn a function value `handlerFun` into a catch case for a try.

            If `handlerFun` is a partial function, translate to

            ```
              case ex =>
                val ev$1 = handlerFun
                if ev$1.isDefinedAt(ex) then ev$1.apply(ex) else throw ex
            ```

            Otherwise translate to

            ```
               case ex => handlerFun.apply(ex)
            ```
        """
        handler = TypedSplice(handlerFun)
        excId = Ident(nme.DEFAULT_EXCEPTION_NAME)

        rhs =
            if handlerFun.tpe.widen.isRef(defn.PartialFunctionClass):
                tmpName = UniqueName.fresh()
                tmpId = Ident(tmpName)
                init = ValDef(tmpName, TypeTree(), handler)

                test =
                    If(
                        Apply(Select(tmpId, nme.isDefinedAt), excId),
                        Apply(Select(tmpId, nme.apply), excId),
                        Throw(excId)
                    )

                Block(init :: Nil, test)
            else: Apply(Select(handler, nme.apply), excId)

        CaseDef(excId, EmptyTree, rhs)

    def refinedTypeToClass(parent: tpd.Tree, refinements: List[Tree])(using Context): TypeDef =
        """ Create a class definition with the same info as the refined type given by `parent`
            and `refinements`.

            ```
                parent { refinements }
            ==>
                trait <refinement> extends core { this: self => refinements }
            ```

            Here, `core` is the (possibly parameterized) class part of `parent`.
            If `parent` is the same as `core`, self is empty. Otherwise `self` is `parent`.

            Example: Given

            ```
                class C
                type T1 = C { type T <: A }
            ```

            the refined type

            ```
                T1 { type T <: B }
            ```

            is expanded to

            ```
                trait <refinement> extends C { this: T1 => type T <: A }
            ```

            The result of this method is used for validity checking, is thrown away afterwards.
            @param parent  The type of `parent`
        """
        def stripToCore(tp: Type): List[Type] =
            match tp:
            case (tp: AppliedType): tp :: Nil
            case (tp: TypeRef) if tp.symbol.isClass: tp :: Nil  # monomorphic class type
            case (tp: TypeProxy): stripToCore(tp.underlying)
            case AndType(tp1, tp2): stripToCore(tp1) ::: stripToCore(tp2)
            case _: defn.AnyType :: Nil

        refinements1 =
            Trees.flatten:
                refinements.mapConserve:
                    case (tree: ValDef) if tree.mods.`is`(Mutable):
                        getter =
                            cpy.DefDef(tree)(name = tree.name, paramss = Nil, tpt = tree.tpt, rhs = tree.rhs).withFlags:
                                tree.mods.flags & (AccessFlags | Synthetic)

                        setterParam = makeSyntheticParameter(tpt = tree.tpt)

                        setter =
                            cpy.DefDef(tree)(name = tree.name.setterName, paramss = List(List(setterParam)), tpt = untpd.scalaUnit, rhs = EmptyTree).withFlags:
                                tree.mods.flags & (AccessFlags | Synthetic)

                        Thicket(getter, setter)
                    case tree: tree

        parentCores = stripToCore(parent.tpe)
        untpdParent = TypedSplice(parent)
        val (classParents, _self_) =
            if (parentCores.length == 1 and (parent.tpe is parentCores.head)): (untpdParent :: Nil, EmptyValDef)
            else: (parentCores `map` TypeTree, ValDef(nme.WILDCARD, untpdParent, EmptyTree))
        impl = Template(emptyConstructor, classParents, Nil, _self_, refinements1)
        TypeDef(tpnme.REFINE_CLASS, impl).withFlags(Trait)

    def makeFunctionWithValDefs(tree: Function)(using Context): Function =
        """ Ensure the given function tree use only ValDefs for parameters.
            For example,
            ```
                FunctionWithMods(List(TypeTree(A), TypeTree(B)), body, mods, erasedParams)
            ```
            gets converted to
            ```
                FunctionWithMods(List(ValDef(x$1, A), ValDef(x$2, B)), body, mods, erasedParams)
            ```
        """
        val Function(args, result) = tree
        match args:
        case (_: ValDef) :: _: tree  # ValDef case can be easily handled
        case _ if not ctx.mode.`is`(Mode.Type): tree
        case _:
            applyVParams =
                args.zipWithIndex.map:
                    case (p, n): makeSyntheticParameter(n + 1, p)

            cpy.Function(tree)(applyVParams, result).asInstanceOf[untpd.Function]

    private def getVariables(tree: Tree, shouldAddGiven: Context ?=> Bind => Boolean)(using Context): List[VarInfo] =
        """ Returns list of all pattern variables, possibly with their types,
            without duplicates.
        """
        buf = ListBuffer.empty[VarInfo]
        def seenName(name: Name) = buf `exists` (_._1.name == name)

        def add(named: NameTree, t: Tree): Unit =
            if (not seenName(named.name) and named.name.isTermName): buf += (named, t)

        def collect(tree: Tree): Unit =
            match tree:
            case Bind(nme.WILDCARD, tree1) as tree:
                if tree.mods.`is`(Given):
                    val Typed(_, tpt) = (tree1: @unchecked)
                    if shouldAddGiven(tree): add(tree, tpt)
                collect(tree1)
            case Bind(_, Typed(tree1, tpt)) as tree:
                if not (tree.mods.`is`(Given) and not shouldAddGiven(tree)): add(tree, tpt)
                collect(tree1)
            case Bind(_, tree1) as tree:
                add(tree, TypeTree())
                collect(tree1)
            case Typed(id: Ident, t) if isVarPattern(id) and id.name != nme.WILDCARD and not isSpread(tree):
                add(id, t)
            case (id: Ident) if isVarPattern(id) and id.name != nme.WILDCARD: add(id, TypeTree())
            case Apply(_, args): args `foreach` collect
            case Typed(expr, _): collect(expr)
            case NamedArg(_, arg): collect(arg)
            case SeqLiteral(elems, _): elems `foreach` collect
            case Alternative(trees):
                for tree in trees:
                    for (vble, _) in getVariables(tree, shouldAddGiven):
                        report.error(IllegalVariableInPatternAlternative(vble.symbol.name), vble.srcPos)
            case Annotated(arg, _): collect(arg)
            case InterpolatedString(_, segments): segments `foreach` collect
            case InfixOp(left, _, right):
                collect(left)
                collect(right)
            case PrefixOp(_, od): collect(od)
            case Parens(tree): collect(tree)
            case Tuple(trees): trees `foreach` collect
            case Thicket(trees): trees `foreach` collect
            case Block(Nil, expr): collect(expr)
            case Quote(body, _):
                new UntypedTreeTraverser:
                    def traverse(tree: untpd.Tree)(using Context): Unit =
                        match tree:
                        case SplicePattern(body, _, _): collect(body)
                        case _: traverseChildren(tree)
                .traverse(body)
            case _: ()

        collect(tree)
        buf.toList
