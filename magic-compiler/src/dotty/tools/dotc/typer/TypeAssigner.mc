# package dotty.tools
# package dotc
# package typer
from .core import *
from .ast import *
from .Contexts import *
from .ContextOps import *
from .Constants import *
from .Types import *
from .Symbols import *
from .Names import *
from .Flags import *
from .Decorators import *
from .ErrorReporting import *
from .Annotations import *
from .Denotations import *
from .SymDenotations import *
from .StdNames import *
from .util import SrcPos
from .NameOps import *
from .collection import mutable
from .reporting import *
from .reporting.messages import CannotBeAccessed, DuplicateNamedTypeParameter, NotAMember, SuperQualMustBeParent, UndefinedNamedTypeParameter
from .Checking import checkNoPrivateLeaks, checkNoWildcard
from .util import Property
from .transform import Splicer
from .config import Feature

trait TypeAssigner:
    from .tpd import *
    from .TypeAssigner import *

    open def qualifyingClass(tree: untpd.Tree, qual: Name, packageOK: Boolean)(using Context): Symbol =
        """ The qualifying class of a this or super with prefix `qual` (which might be empty).
            @param packageOK   The qualifier may refer to a package.
        """
        # `this` in a polymorphic function type never refers to the desugared refinement.
        # In other refinements, `this` does refer to the refinement but is deprecated
        # (see `Checking#checkRefinementNonCyclic`).
        def qualifies(sym: Symbol) =
            sym.isClass and not (sym.isRefinementClass and sym.derivesFrom(defn.PolyFunctionClass))
            and (qual.isEmpty or sym.name == qual or sym.`is`(Module) and sym.name.stripModuleClassSuffix == qual)

        match ctx.outersIterator.map(_.owner).find(qualifies):
        case Some(c) if packageOK or not c.`is`(Package): c
        case _:
            report.error(
                if qual.isEmpty: em"{tree} can be used only in a class, object, or template" else: em"{qual} is not an enclosing class",
                tree.srcPos
            )
            NoSymbol

    open def avoidingType(expr: Tree, bindings: List[Tree])(using Context): Type =
        avoidingType(expr.tpe, bindings)

    open def avoidingType(tpe: Type, bindings: List[Tree])(using Context): Type =
        syms = localSyms(bindings).filterConserve(_.isTerm)
        replacements = bindings.flatMap(b => b.getAttachment(InlineProxySkolem).map(x => (b.symbol, x)))
        if replacements.isEmpty: TypeOps.avoid(tpe, syms) else: TypeOps.avoid(tpe, syms, replacements.toMap)

    open def avoidPrivateLeaks(sym: Symbol)(using Context): Type =
        if sym.owner.isClass and not sym.isOneOf(JavaOrPrivateOrSynthetic): checkNoPrivateLeaks(sym)
        else: sym.info

    private def toRepeated(tree: Tree, `from`: ClassSymbol)(using Context): Tree =
        Typed(tree, TypeTree(tree.tpe.widen.translateToRepeated(`from`), inferred = True))

    open def seqToRepeated(tree: Tree)(using Context): Tree = toRepeated(tree, defn.SeqClass)
    open def arrayToRepeated(tree: Tree)(using Context): Tree = toRepeated(tree, defn.ArrayClass)

    def reallyExists(denot: Denotation)(using Context): Boolean =
        """ A denotation exists really if it exists and does not point to a stale symbol."""
        try:
            match denot:
            case (denot: SymDenotation): denot.exists and not denot.isAbsent()
            case (denot: SingleDenotation):
                sym = denot.symbol
                (sym `eq` NoSymbol) or reallyExists(sym.denot)
            case _: True
        except StaleSymbol as ex: False

    open def accessibleType(tpe: Type, superAccess: Boolean)(using Context): Type =
        """ If `tpe` is a named type, return the type with those alternatives as denotations
            which are accessible (or NoType, if no alternatives are accessible).

            Also performs the following normalizations on the type `tpe`.
            (1) if the owner of the denotation is a package object, it is assured
                that the package object shows up as the prefix.
            (2) in Java compilation units, `Object` is replaced by `defn.FromJavaObjectType`
        """
        if ctx.isJava and tpe.isAnyRef: defn.FromJavaObjectType
        else:
            match tpe:
            case (tpe: NamedType):
                tpe1 = tpe.makePackageObjPrefixExplicit
                if tpe1 `ne` tpe: accessibleType(tpe1, superAccess)
                else:
                    pre = tpe.prefix
                    name = tpe.name
                    d = tpe.denot.accessibleFrom(pre, superAccess)
                    if d `eq` tpe.denot: tpe
                    else if d.exists: tpe.withDenot(d)
                    else:
                        # it could be that we found an inaccessible private member, but there is
                        # an inherited non-private member with the same name and signature.
                        d2 = pre.nonPrivateMember(name).accessibleFrom(pre, superAccess)
                        if reallyExists(d2): tpe.withDenot(d2) else: NoType
            case tpe: tpe

    open def ensureAccessible(tpe: Type, superAccess: Boolean, pos: SrcPos)(using Context): Type =
        """ Try to make `tpe` accessible, emit error if not possible"""
        tpe1 = accessibleType(tpe, superAccess)
        if tpe1.exists: tpe1
        else:
            match tpe:
            case (tpe: NamedType):
                if tpe.termSymbol.hasPublicInBinary and tpd.enclosingInlineds.nonEmpty: tpe
                else: inaccessibleErrorType(tpe, superAccess, pos)
            case _: tpe

    open def maybeSkolemizePrefix(qualType: Type, name: Name)(using Context): Type =
        """ Return a potentially skolemized version of `qualTpe` to be used
            as a prefix when selecting `name`.

            @see QualSkolemType, TypeOps#asSeenFrom
        """
        if (name.isTermName and not TypeOps.isLegalPrefix(qualType)): QualSkolemType(qualType)
        else: qualType

    open def selectionType(tree: untpd.RefTree, qual1: Tree)(using Context): Type =
        """ The type of the selection `tree`, where `qual1` is the typed qualifier part."""
        qualType =
            qualType0 = qual1.tpe.widenIfUnstable
            if not qualType0.hasSimpleKind and tree.name != nme.CONSTRUCTOR:
                # constructors are selected on type constructor, type arguments are passed afterwards
                errorType(em"{qualType0} takes type parameters", qual1.srcPos)
            else if not qualType0.isInstanceOf[TermType] and not qualType0.isError:
                errorType(em"{qualType0} is illegal as a selection prefix", qual1.srcPos)
            else: qualType0

        def arrayElemType =
            match qual1.tpe.widen:
            case JavaArrayType(elemtp): elemtp
            case qualType:
                report.error(em"Expected Array but was {qualType}", tree.srcPos)
                defn.NothingType

        name = tree.name
        p = nme.primitive
        match name:
        case p.arrayApply: MethodType(defn.IntType :: Nil, arrayElemType)
        case p.arrayUpdate: MethodType(defn.IntType :: arrayElemType :: Nil, defn.UnitType)
        case p.arrayLength: MethodType(Nil, defn.IntType)
        # Note that we do not need to handle calls to Array[T]#clone() specially:
        # The JLS section 10.7 says "The return type of the clone method of an array type
        # T[] is T[]", but the actual return type at the bytecode level is Object which
        # is casted to T[] by javac. Since the return type of Array[T]#clone() is Array[T],
        # this is exactly what Erasure will do.
        case _:
            pre = maybeSkolemizePrefix(qualType, name)

            mbr =
                if ctx.isJava:
                    # don't look in the companion class here if qual is a module,
                    # we use backtracking to instead change the qual to the companion class
                    # if this fails.
                    ctx.javaFindMember(name, pre, lookInCompanion = False)
                else: qualType.findMember(name, pre)

            if reallyExists(mbr) and NamedType.validPrefix(qualType): qualType.select(name, mbr)
            else if qualType.isErroneous or name.toTermName == nme.ERROR: UnspecifiedErrorType
            else: NoType
    end selectionType

    open def importSuggestionAddendum(pt: Type)(using Context): String = ""

    open def notAMemberErrorType(tree: untpd.Select, qual: Tree, proto: Type)(using Context): ErrorType =
        qualType = qual.tpe.widenIfUnstable
        def kind = if tree.isType: "type" else: "value"

        foundWithoutNull =
            match qualType:
            case OrNull(qualType1) if ctx.explicitNulls and qualType1 <:< defn.ObjectType:
                name = tree.name
                pre = maybeSkolemizePrefix(qualType1, name)
                reallyExists(qualType1.findMember(name, pre))
            case _: False

        def addendum =
            err.selectErrorAddendum(tree, qual, qualType, importSuggestionAddendum, foundWithoutNull) + err.transparentInlineSelectAddendum(qual)

        val msg: Message =
            if tree.name == nme.CONSTRUCTOR: em"{qualType} does not have a constructor"
            else: NotAMember(qualType, tree.name, kind, proto, addendum)

        errorType(msg, tree.srcPos)

    open def inaccessibleErrorType(tpe: NamedType, superAccess: Boolean, pos: SrcPos)(using Context): Type =
        if tpe.isError: tpe else: errorType(CannotBeAccessed(tpe, superAccess), pos)

    open def processAppliedType(tp: Type)(using Context): Type =
        match tp:
        case AppliedType(tycon, args):
            constr = tycon.typeSymbol
            if constr == defn.andType: AndType(args(0), args(1))
            else if constr == defn.orType: OrType(args(0), args(1), soft = False)
            else: tp
        case _: tp

    open def assignType(tree: untpd.Ident, tp: Type)(using Context): Ident =
        """ Type assignment method. Each method takes as parameters
             - an untpd.Tree to which it assigns a type,
             - typed child trees it needs to access to compute that type,
             - any further information it needs to access to compute that type.
        """
        tree.withType(tp)

    open def assignType(tree: untpd.Select, tp: Type)(using Context): Select =
        ConstFold.Select(tree.withType(tp))

    open def assignType(tree: untpd.Select, qual: Tree)(using Context): Select =
        rawType = selectionType(tree, qual)
        checkedType = ensureAccessible(rawType, qual.isInstanceOf[Super], tree.srcPos)
        ownType = checkedType.orElse(notAMemberErrorType(tree, qual, WildcardType))
        assignType(tree, ownType)

    open def typeOfNew(tpt: Tree)(using Context): Type =
        """ Normalize type T appearing in a new T by following eta expansions to
            avoid higher-kinded types.
        """
        match tpt.tpe.dealias:
        case TypeApplications.EtaExpansion(tycon): tycon
        case t: tpt.tpe

    open def assignType(tree: untpd.New, tpt: Tree)(using Context): New = tree.withType(typeOfNew(tpt))

    open def assignType(tree: untpd.Literal)(using Context): Literal =
        tree.withType:
            value = tree.const
            match value.tag:
            case UnitTag: defn.UnitType
            case NullTag: defn.NullType
            case _: if (ctx.erasedTypes): value.tpe else: ConstantType(value)

    open def assignType(tree: untpd.This)(using Context): This =
        cls = qualifyingClass(tree, tree.qual.name, packageOK = False)
        tree.withType:
            if (cls.isClass): cls.thisType
            else: errorType(em"not a legal qualifying class for this", tree.srcPos)

    open def superType(qualType: Type, mix: untpd.Ident, mixinClass: Symbol, pos: SrcPos)(using Context) =
        match qualType:
        case (err: ErrorType): err
        case ThisType(_) as qtype:
            cls = qtype.cls

            def findMixinSuper(site: Type): Type =
                match site.parents `filter` (_.typeSymbol.name == mix.name):
                case p :: Nil: p.typeConstructor
                case Nil: errorType(SuperQualMustBeParent(mix, cls), pos)
                case p :: q :: _: errorType(em"ambiguous parent class qualifier", pos)

            owntype =
                if (mixinClass.exists): mixinClass.typeRef
                else if (not mix.isEmpty): findMixinSuper(cls.info)
                else if (ctx.erasedTypes): cls.info.firstParent.typeConstructor
                else:
                    ps = cls.classInfo.parents
                    if ps.isEmpty: defn.AnyType else: ps.reduceLeft(AndType(_, _))

            SuperType(cls.thisType, owntype)

    open def assignType(tree: untpd.Super, qual: Tree, mixinClass: Symbol = NoSymbol)(using Context): Super =
        untpd.cpy.Super(tree)(qual, tree.mix).withType:
            superType(qual.tpe, tree.mix, mixinClass, tree.srcPos)

    private type SkolemBuffer = mutable.ListBuffer[(Tree, SkolemType)]

    open def safeSubstParam(tp: Type, pref: ParamRef, argType: Type, recordSkolem: (SkolemType => Unit) | Null = None)(using Context): Type =
        """ Substitute argument type `argType` for parameter `pref` in type `tp`,
            skolemizing the argument type if it is not stable and `pref` occurs in `tp`.
            If skolemization happens the new SkolemType is passed to `recordSkolem`
            provided the latter is non-null.
        """
        tp1 = tp.substParam(pref, argType)
        if (tp1 `eq` tp) or argType.isStable: tp1
        else:
            narrowed = SkolemType(argType.widen)
            if recordSkolem != None: recordSkolem(narrowed)
            tp.substParam(pref, narrowed)

    private def safeSubstParams(tp: Type, params: List[ParamRef], args: List[Tree], skolems: SkolemBuffer)(using Context): Type =
        """ Substitute types of all arguments `args` for corresponding `params` in `tp`.
            The number of parameters `params` may exceed the number of arguments.
            In this case, only the common prefix is substituted.
            Skolems generated by `safeSubstParam` are stored in `skolems`.
        """
        match args:
        case arg :: args1:
            tp1 = safeSubstParam(tp, params.head, arg.tpe, sk => skolems += (arg, sk))
            safeSubstParams(tp1, params.tail, args1, skolems)
        case Nil: tp

    open def assignType(tree: untpd.Apply, fn: Tree, args: List[Tree])(using Context): Apply =
        var skolems: SkolemBuffer | Null := None

        ownType =
            match fn.tpe.widen:
            case (fntpe: MethodType):
                if fntpe.paramInfos.hasSameLengthAs(args) or ctx.phase.prev.relaxedTyping:
                    if fntpe.isResultDependent:
                        skolems := new mutable.ListBuffer
                        safeSubstParams(fntpe.resultType, fntpe.paramRefs, args, skolems.nn)
                    else: fntpe.resultType
                else:
                    # fast path optimization

                    erroringPhase =
                        if Splicer.inMacroExpansion: i"{ctx.phase} (while expanding macro)" else: ctx.phase.prev.toString

                    errorType(
                        em"wrong number of arguments at {erroringPhase} for {fntpe}: {fn.tpe}, expected: {fntpe.paramInfos.length}, found: {args.length}",
                        tree.srcPos
                    )
            case (err: ErrorType): err
            case t:
                if (ctx.settings.Ydebug.value): new FatalError("").printStackTrace()
                errorType(err.takesNoParamsMsg(fn, ""), tree.srcPos)

        app = tree.withType(ownType)
        if skolems != None and skolems.nn.nonEmpty and skolems.nn.size == skolems.nn.toSet.size:  # @notional why is `.nn` needed here?  # each skolemized argument is unique
            app.putAttachment(SkolemizedArgs, skolems.nn.toMap)
        ConstFold.Apply(app)

    open def assignType(tree: untpd.TypeApply, fn: Tree, args: List[Tree])(using Context): TypeApply =
        def fail = tree.withType(errorType(err.takesNoParamsMsg(fn, "type "), tree.srcPos))
        ConstFold:
            match fn.tpe.widen:
            case (pt: TypeLambda):
                tree.withType:
                    paramNames = pt.paramNames
                    if (hasNamedArg(args)):
                        paramBoundsByName = paramNames.zip(pt.paramInfos).toMap
                        # Type arguments which are specified by name (immutable after this first loop)
                        namedArgMap = mutable.Map.empty[Name, Type]
                        for case NamedArg(name, arg) in args:
                            if (namedArgMap.contains(name)): report.error(DuplicateNamedTypeParameter(name), arg.srcPos)
                            else if (not paramNames.contains(name)):
                                report.error(UndefinedNamedTypeParameter(name, paramNames), arg.srcPos)
                            else: namedArgMap(name) := arg.tpe
                        # Holds indexes of non-named typed arguments in paramNames
                        gapBuf = new mutable.ListBuffer[Int]

                        def nextPoly(idx: Int) =
                            newIndex = gapBuf.length
                            gapBuf += idx
                            # Re-index unassigned type arguments that remain after transformation
                            pt.paramRefs(newIndex)

                        # Type parameters after naming assignment, conserving paramNames order
                        val normArgs: List[Type] =
                            paramNames.zipWithIndex.map:
                                case (pname, idx): namedArgMap.getOrElse(pname, nextPoly(idx))

                        transform =
                            new TypeMap:
                                def apply(t: Type) =
                                    match t:
                                    case TypeParamRef(`pt`, idx): normArgs(idx)
                                    case _: mapOver(t)

                        resultType1 = transform(pt.resultType)
                        if (gapBuf.isEmpty): resultType1
                        else:
                            gaps = gapBuf.toList
                            pt.derivedLambdaType(
                                gaps.map(paramNames),
                                gaps.map(idx => transform(pt.paramInfos(idx)).bounds),
                                resultType1
                            )
                    else if not args.hasSameLengthAs(paramNames):
                        wrongNumberOfTypeArgs(fn.tpe, pt.typeParams, args, tree.srcPos)
                    else:
                        # Make sure arguments don't contain the type `pt` itself.
                        # Make a copy of `pt` if that's the case.
                        # This is done to compensate for the fact that normally every
                        # reference to a polytype would have to be a fresh copy of that type,
                        # but we want to avoid that because it would increase compilation cost.
                        # See pos/i6682a.scala for a test case where the defensive copying matters.
                        needsFresh = new ExistsAccumulator(_ `eq` pt, StopAt.`None`, forceLazy = False)
                        argTypes = args.tpes

                        pt1 =
                            if argTypes.exists(needsFresh(False, _)): pt.newLikeThis(pt.paramNames, pt.paramInfos, pt.resType)
                            else: pt

                        pt1.instantiate(argTypes)
            case (err: ErrorType): tree.withType(err)
            case (ref: TermRef) if ref.isOverloaded:
                disambiguated = ref.denot.suchThat(_.info.isInstanceOf[PolyType])
                if (disambiguated.exists):
                    fn1 = fn.withType(ref.withDenot(disambiguated))
                    tree1 = untpd.cpy.TypeApply(tree)(fn1, args)
                    assignType(tree1, fn1, args)
                else: fail
            case _:
                #println(i"bad type: $fn: ${fn.symbol} / ${fn.symbol.isType} / ${fn.symbol.info}") // DEBUG
                fail

    open def assignType(tree: untpd.Typed, tpt: Tree)(using Context): Typed = tree.withType(tpt.tpe)

    open def assignType(tree: untpd.NamedArg, arg: Tree)(using Context): NamedArg =
        tree.withType(arg.tpe)

    open def assignType(tree: untpd.Assign)(using Context): Assign = tree.withType(defn.UnitType)

    open def assignType(tree: untpd.Block, stats: List[Tree], expr: Tree)(using Context): Block =
        tree.withType(avoidingType(expr, stats))

    open def assignType(tree: untpd.Inlined, bindings: List[Tree], expansion: Tree)(using Context): Inlined =
        tree.withType(avoidingType(expansion, bindings))

    open def assignType(tree: untpd.If, thenp: Tree, elsep: Tree)(using Context): If =
        tree.withType(thenp.tpe | elsep.tpe)

    open def assignType(tree: untpd.Closure, meth: Tree, target: Tree)(using Context): Closure =
        tree.withType:
            if target.isEmpty:
                def methTypeWithoutEnv(info: Type): Type =
                    match info:
                    case (mt: MethodType):
                        dropLast = tree.env.length
                        paramNames = mt.paramNames.dropRight(dropLast)
                        paramInfos = mt.paramInfos.dropRight(dropLast)
                        mt.derivedLambdaType(paramNames, paramInfos)
                    case (pt: PolyType): pt.derivedLambdaType(resType = methTypeWithoutEnv(pt.resType))

                methodicType = if tree.env.isEmpty: meth.tpe.widen else: methTypeWithoutEnv(meth.tpe.widen)

                # Gross hack to support bootstrapping with 3.8.4:
                # PickleQuotes expected a quote closure to be of FunctionN form.
                # This is now fixed, but 3.8.4 still has the old behavior. So we cannot
                # generate closures with RefinedTypes under 3.8.4.
                # TODO: Remove quotesException once we bootstrap with 3.10.
                quotesException =
                    match meth.tpe.widen:
                    case (mt: MethodType): mt.paramInfos.exists(pinfo => pinfo.typeSymbol == defn.QuotesClass)
                    case _: False

                # When capture checking is on, we want a closure's inferred type to
                # expose its user-written parameter names as a dependent function
                # type, so they print and appear in capture sets as written. We do
                # this only for closures that actually carry meaningful names
                # originating from user source.
                keepsParamNamesUnderCC =  # RefinedType is invalid after erasure  # skip empty/synthetic/wildcard/contextual params
                    Feature.ccEnabled and not ctx.erasedTypes and methodicType.hasMeaningfulParamNames
                    and not quotesException
                # TODO drop once we bootstrap with 3.10

                methodicType.toFunctionType(
                    isJava = meth.symbol.`is`(JavaDefined),
                    alwaysDependent = keepsParamNamesUnderCC
                )
            else: target.tpe

    open def assignType(tree: untpd.CaseDef, pat: Tree, body: Tree)(using Context): CaseDef =
        ownType =
            if (body.isType):
                params1 = pat.bindTypeSymbols

                params2 =
                    match pat.tpe:
                    case AppliedType(tycon, args):
                        tparams = tycon.typeParamSymbols
                        params1.mapconserve: param =>
                            info1 = param.info
                            info2 = info1.subst(tparams, args)
                            if info2 `eq` info1: param else: param.copy(info = info2).asType
                    case _: params1

                matchCase1 = defn.MatchCase(pat.tpe, body.tpe)
                matchCase2 = if params2 `eq` params1: matchCase1 else: matchCase1.substSym(params1, params2)
                HKTypeLambda.fromParams(params2, matchCase2)
            else: body.tpe

        tree.withType(ownType)

    open def assignType(tree: untpd.Match, scrutinee: Tree, cases: List[CaseDef])(using Context): Match =
        tree.withType(TypeComparer.lub(cases.tpes))

    open def assignType(tree: untpd.Labeled)(using Context): Labeled =
        tree.withType(tree.bind.symbol.info)

    open def assignType(tree: untpd.Return)(using Context): Return = tree.withType(defn.NothingType)

    open def assignType(tree: untpd.WhileDo)(using Context): WhileDo =
        tree.withType(if (tree.cond `eq` EmptyTree): defn.NothingType else: defn.UnitType)

    open def assignType(tree: untpd.Try, expr: Tree, cases: List[CaseDef])(using Context): Try =
        if (cases.isEmpty): tree.withType(expr.tpe)
        else: tree.withType(TypeComparer.lub(expr.tpe :: cases.tpes))

    open def assignType(tree: untpd.SeqLiteral, elems: List[Tree], elemtpt: Tree)(using Context): SeqLiteral =
        tree.withType(seqLitType(tree, elemtpt.tpe))

    open def assignType(tree: untpd.SingletonTypeTree, ref: Tree)(using Context): SingletonTypeTree =
        tree.withType(ref.tpe)

    open def assignType(tree: untpd.RefinedTypeTree, parent: Tree, refinements: List[Tree], refineCls: ClassSymbol)(using Context): RefinedTypeTree =
        """ Assign type of RefinedType.
            Refinements are typed as if they were members of refinement class `refineCls`.
        """
        def addRefinement(parent: Type, refinement: Tree): Type =
            rsym = refinement.symbol
            rinfo = if (rsym.`is`(Accessor)): rsym.info.resultType else: rsym.info
            if (rinfo.isError): rinfo  # can happen after failure in self type definition
            else if (not rinfo.exists): parent
            else: RefinedType(parent, rsym.name, rinfo.curryPolyFunction(parent.typeSymbol))

        refined = refinements.foldLeft(parent.tpe)(addRefinement)
        tree.withType(RecType.closeOver(rt => refined.substThis(refineCls, rt.recThis)))

    open def assignType(tree: untpd.AppliedTypeTree, tycon: Tree, args: List[Tree])(using Context): AppliedTypeTree =
        assert(not hasNamedArg(args) or ctx.reporter.errorsReported, tree)
        tparams = tycon.tpe.typeParams

        ownType =
            if tparams.hasSameLengthAs(args): processAppliedType(tycon.tpe.appliedTo(args.tpes))
            else: wrongNumberOfTypeArgs(tycon.tpe, tparams, args, tree.srcPos)

        tree.withType(ownType)

    open def assignType(tree: untpd.LambdaTypeTree, tparamDefs: List[TypeDef], body: Tree)(using Context): LambdaTypeTree =
        validParams =
            tparamDefs.filterConserve: tdef =>
                ok = tdef.symbol.isType
                if not ok: assert(ctx.reporter.errorsReported)
                ok

        tree.withType(HKTypeLambda.fromParams(validParams.map(_.symbol.asType), body.tpe))

    open def assignType(tree: untpd.MatchTypeTree, bound: Tree, scrutinee: Tree, cases: List[CaseDef])(using Context): MatchTypeTree =
        boundType = if (bound.isEmpty): defn.AnyType else: bound.tpe
        tree.withType(MatchType(boundType, scrutinee.tpe, cases.tpes))

    open def assignType(tree: untpd.ByNameTypeTree, result: Tree)(using Context): ByNameTypeTree =
        tree.withType(ExprType(result.tpe))

    open def assignType(tree: untpd.TypeBoundsTree, lo: Tree, hi: Tree, alias: Tree)(using Context): TypeBoundsTree =
        tree.withType:
            if not alias.isEmpty: alias.tpe
            else if lo `eq` hi: AliasingBounds(lo.tpe)
            else: TypeBounds(lo.tpe, hi.tpe)

    open def assignType(tree: untpd.Bind, sym: Symbol)(using Context): Bind =
        tree.withType(NamedType(NoPrefix, sym))

    open def assignType(tree: untpd.Alternative, trees: List[Tree])(using Context): Alternative =
        tree.withType(TypeComparer.lub(trees.tpes))

    open def assignType(tree: untpd.UnApply, proto: Type)(using Context): UnApply = tree.withType(proto)

    open def assignType(tree: untpd.Splice, expr: Tree)(using Context): Splice =
        tpe =  # Quotes ?=> Expr[T]  # Expr[T]
            expr.tpe.baseType(defn.FunctionSymbol(1, isContextual = True)).argTypes.last.baseType(defn.QuotedExprClass).argTypes.head
        # T

        tree.withType(tpe)

    open def assignType(tree: untpd.QuotePattern, proto: Type)(using Context): QuotePattern =
        tree.withType(proto)

    open def assignType(tree: untpd.ValDef, sym: Symbol)(using Context): ValDef =
        tree.withType(if (sym.exists): assertExists(sym.termRef) else: NoType)

    open def assignType(tree: untpd.DefDef, sym: Symbol)(using Context): DefDef =
        tree.withType(sym.termRef)

    open def assignType(tree: untpd.TypeDef, sym: Symbol)(using Context): TypeDef =
        tree.withType(sym.typeRef)

    open def assertExists(tp: Type): Type =
        assert(tp != NoType)
        tp

    open def assignType(tree: untpd.Import, sym: Symbol)(using Context): Import =
        tree.withType(sym.termRef)

    open def assignType(tree: untpd.Export)(using Context): Export = tree.withType(defn.UnitType)

    open def assignType(tree: untpd.Annotated, arg: Tree, annotTree: Tree)(using Context): Annotated =
        assert(tree.isType)  # annotating a term is done via a Typed node, can't use Annotate directly
        if annotClass(annotTree).exists: tree.withType(AnnotatedType(arg.tpe, Annotation(annotTree)))
        else:
            # this can happen if cyclic reference errors occurred when typing the annotation
            tree.withType(errorType(em"Malformed annotation {tree}, will be ignored", annotTree.srcPos))

    open def assignType(tree: untpd.PackageDef, pid: Tree)(using Context): PackageDef =
        tree.withType(pid.symbol.termRef)

    open def assignType(tree: untpd.Hole, tpt: Tree)(using Context): Hole = tree.withType(tpt.tpe)

object TypeAssigner extends TypeAssigner:
    private[dotc] val SkolemizedArgs = new Property.StickyKey[Map[tpd.Tree, SkolemType]]
    """ An attachment on an application indicating a map from arguments to the skolem types
        that were created in safeSubstParams.
        We use StickyKey so the Inlining phase can reuse the
        same skolems for path-dependent types in the expansion (see #26153).
    """

    private[dotc] val InlineProxySkolem = new Property.StickyKey[SkolemType]
    """ Sticky attachment on an inline argument proxy ValDef, the typer skolem
        that this proxy stands for (#26153 / #26810). Proxy itself keeps a widened
        type and `avoidingType` recovers the skolem when eliminating the proxy from
        the Inlined result type.
    """

    def seqLitType(tree: untpd.SeqLiteral, elemType: Type)(using Context) =
        match tree:
        case (tree: untpd.JavaSeqLiteral): defn.ArrayOf(elemType)
        case _: if ctx.erasedTypes: defn.SeqType else: defn.SeqType.appliedTo(elemType)
