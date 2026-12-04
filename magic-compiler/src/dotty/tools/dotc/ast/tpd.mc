# package dotty.tools
# package dotc
# package ast
from .core import *
from .core.TypeErrors import TypeError
from .Annotations import *
from .Constants import *
from .Contexts import *
from .Decorators import *
from .DenotTransformers import *
from .Flags import *
from .NameKinds import OuterSelectName, TempResultName
from .NameOps import *
from .Names import *
from .Symbols import *
from .StdNames import *
from .Trees import *
from .Types import *
from .typer import ConstFold, ProtoTypes
from .transform import Erasure, ExplicitOuter
from .config import Feature, Printers
from .Printers import typr
from .util import Property, SourceFile, Spans
from .Spans import *
from scala.annotation import tailrec
from scala.collection import immutable, mutable

object tpd extends Trees.Instance[Type], TypedTreeInfo:
    """ Some creators for typed trees"""
    private def ta(using Context) = ctx.typeAssigner
    def Ident(tp: NamedType)(using Context): Ident = ta.assignType(untpd.Ident(tp.name), tp)

    def Select(qualifier: Tree, name: Name)(using Context): Select =
        ta.assignType(untpd.Select(qualifier, name), qualifier)

    def Select(qualifier: Tree, tp: NamedType)(using Context): Select =
        untpd.Select(qualifier, tp.name).withType(tp)

    def This(cls: ClassSymbol)(using Context): This =
        untpd.This(untpd.Ident(cls.name)).withType(cls.thisType)

    def Super(qual: Tree, mix: untpd.Ident, mixinClass: Symbol)(using Context): Super =
        ta.assignType(untpd.Super(qual, mix), qual, mixinClass)

    def Super(qual: Tree, mixName: TypeName, mixinClass: Symbol = NoSymbol)(using Context): Super =
        Super(qual, if (mixName.isEmpty): untpd.EmptyTypeIdent else: untpd.Ident(mixName), mixinClass)

    def Apply(fn: Tree, args: List[Tree])(using Context): Apply =
        match fn:
        case Block(Nil, expr): Apply(expr, args)
        case (_: RefTree) | (_: GenericApply) | (_: Inlined) | (_: Hole):
            ta.assignType(untpd.Apply(fn, args), fn, args)
        case _:
            assert(ctx.reporter.errorsReported or ctx.tolerateErrorsForBestEffort)
            ta.assignType(untpd.Apply(fn, args), fn, args)

    def TypeApply(fn: Tree, args: List[Tree])(using Context): TypeApply =
        match fn:
        case Block(Nil, expr): TypeApply(expr, args)
        case (_: RefTree) | (_: GenericApply): ta.assignType(untpd.TypeApply(fn, args), fn, args)
        case _:
            assert(
                ctx.reporter.errorsReported or ctx.tolerateErrorsForBestEffort,
                s"unexpected tree for type application: {fn}"
            )
            ta.assignType(untpd.TypeApply(fn, args), fn, args)

    def Literal(const: Constant)(using Context): Literal = ta.assignType(untpd.Literal(const))
    def unitLiteral(using Context): Literal = Literal(Constant(())).withAttachment(SyntheticUnit, ())
    def nullLiteral(using Context): Literal = Literal(Constant(None))
    def New(tpt: Tree)(using Context): New = ta.assignType(untpd.New(tpt), tpt)
    def New(tp: Type)(using Context): New = New(TypeTree(tp))
    def Typed(expr: Tree, tpt: Tree)(using Context): Typed = ta.assignType(untpd.Typed(expr, tpt), tpt)

    def NamedArg(name: Name, arg: Tree)(using Context): NamedArg =
        ta.assignType(untpd.NamedArg(name, arg), arg)

    def Assign(lhs: Tree, rhs: Tree)(using Context): Assign = ta.assignType(untpd.Assign(lhs, rhs))

    def Block(stats: List[Tree], expr: Tree)(using Context): Block =
        ta.assignType(untpd.Block(stats, expr), stats, expr)

    def seq(stats: List[Tree], expr: Tree)(using Context): Tree =
        """ Join `stats` in front of `expr` creating a new block if necessary"""
        if (stats.isEmpty): expr
        else:
            match expr:
            case Block(_, _: Closure): Block(stats, expr)  # leave closures in their own block
            case Block(estats, eexpr):
                cpy.Block(expr)(stats ::: estats, eexpr).withType(ta.avoidingType(eexpr, stats))
            case _: Block(stats, expr)

    def If(cond: Tree, thenp: Tree, elsep: Tree)(using Context): If =
        ta.assignType(untpd.If(cond, thenp, elsep), thenp, elsep)

    def InlineIf(cond: Tree, thenp: Tree, elsep: Tree)(using Context): If =
        ta.assignType(untpd.InlineIf(cond, thenp, elsep), thenp, elsep)

    def Closure(env: List[Tree], meth: Tree, tpt: Tree)(using Context): Closure =
        ta.assignType(untpd.Closure(env, meth, tpt), meth, tpt)

    def Closure(meth: TermSymbol, rhsFn: List[List[Tree]] => Tree, targs: List[Tree] = Nil, targetType: Type = NoType)(using Context): Block =
        """ A function def

            ```
              vparams => expr
            ```

            gets expanded to

            ```
              { def $anonfun(vparams) = expr; Closure($anonfun) }
            ```

            where the closure's type is the target type of the expression (FunctionN, unless
            otherwise specified).
        """
        targetTpt = if (targetType.exists): TypeTree(targetType, inferred = True) else: EmptyTree

        call =
            if (targs.isEmpty): Ident(TermRef(NoPrefix, meth))
            else: TypeApply(Ident(TermRef(NoPrefix, meth)), targs)

        var mdef0 := DefDef(meth, rhsFn)
        mdef = cpy.DefDef(mdef0)(tpt = TypeTree(mdef0.tpt.tpe, inferred = True))
        Block(mdef :: Nil, Closure(Nil, call, targetTpt))

    def Lambda(tpe: MethodType, rhsFn: List[Tree] => Tree)(using Context): Block =
        """ A closure whose anonymous function has the given method type"""
        meth = newAnonFun(ctx.owner, tpe)
        Closure(meth, tss => rhsFn(tss.head).changeOwner(ctx.owner, meth))

    def CaseDef(pat: Tree, guard: Tree, body: Tree)(using Context): CaseDef =
        ta.assignType(untpd.CaseDef(pat, guard, body), pat, body)

    def Match(selector: Tree, cases: List[CaseDef])(using Context): Match =
        ta.assignType(untpd.Match(selector, cases), selector, cases)

    def InlineMatch(selector: Tree, cases: List[CaseDef])(using Context): Match =
        ta.assignType(untpd.InlineMatch(selector, cases), selector, cases)

    def SubMatch(selector: Tree, cases: List[CaseDef])(using Context): Match =
        ta.assignType(untpd.SubMatch(selector, cases), selector, cases)

    def Labeled(bind: Bind, expr: Tree)(using Context): Labeled =
        ta.assignType(untpd.Labeled(bind, expr))

    def Labeled(sym: TermSymbol, expr: Tree)(using Context): Labeled =
        Labeled(Bind(sym, EmptyTree), expr)

    def Return(expr: Tree, `from`: Tree)(using Context): Return =
        ta.assignType(untpd.Return(expr, `from`))

    def Return(expr: Tree, `from`: Symbol)(using Context): Return = Return(expr, Ident(`from`.termRef))

    def WhileDo(cond: Tree, body: Tree)(using Context): WhileDo =
        ta.assignType(untpd.WhileDo(cond, body))

    def Try(block: Tree, cases: List[CaseDef], finalizer: Tree)(using Context): Try =
        ta.assignType(untpd.Try(block, cases, finalizer), block, cases)

    def SeqLiteral(elems: List[Tree], elemtpt: Tree)(using Context): SeqLiteral =
        ta.assignType(untpd.SeqLiteral(elems, elemtpt), elems, elemtpt)

    def JavaSeqLiteral(elems: List[Tree], elemtpt: Tree)(using Context): JavaSeqLiteral =
        ta.assignType(untpd.JavaSeqLiteral(elems, elemtpt), elems, elemtpt).asInstanceOf[JavaSeqLiteral]

    def Inlined(call: Tree, bindings: List[MemberDef], expansion: Tree)(using Context): Inlined =
        ta.assignType(untpd.Inlined(call, bindings, expansion), bindings, expansion)

    def Quote(body: Tree, tags: List[Tree])(using Context): Quote =
        untpd.Quote(body, tags).withBodyType(body.tpe)

    def QuotePattern(bindings: List[Tree], body: Tree, quotes: Tree, proto: Type)(using Context): QuotePattern =
        ta.assignType(untpd.QuotePattern(bindings, body, quotes), proto)

    def Splice(expr: Tree, tpe: Type)(using Context): Splice = untpd.Splice(expr).withType(tpe)
    def Splice(expr: Tree)(using Context): Splice = ta.assignType(untpd.Splice(expr), expr)

    def SplicePattern(pat: Tree, targs: List[Tree], args: List[Tree], tpe: Type)(using Context): SplicePattern =
        untpd.SplicePattern(pat, targs, args).withType(tpe)

    def Hole(isTerm: Boolean, idx: Int, args: List[Tree], content: Tree, tpe: Type)(using Context): Hole =
        untpd.Hole(isTerm, idx, args, content).withType(tpe)

    def TypeTree(tp: Type, inferred: Boolean = False)(using Context): TypeTree =
        (if inferred: untpd.InferredTypeTree() else: untpd.TypeTree()).withType(tp)

    def SingletonTypeTree(ref: Tree)(using Context): SingletonTypeTree =
        ta.assignType(untpd.SingletonTypeTree(ref), ref)

    def RefinedTypeTree(parent: Tree, refinements: List[Tree], refineCls: ClassSymbol)(using Context): Tree =
        ta.assignType(untpd.RefinedTypeTree(parent, refinements), parent, refinements, refineCls)

    def AppliedTypeTree(tycon: Tree, args: List[Tree])(using Context): AppliedTypeTree =
        ta.assignType(untpd.AppliedTypeTree(tycon, args), tycon, args)

    def ByNameTypeTree(result: Tree)(using Context): ByNameTypeTree =
        ta.assignType(untpd.ByNameTypeTree(result), result)

    def LambdaTypeTree(tparams: List[TypeDef], body: Tree)(using Context): LambdaTypeTree =
        ta.assignType(untpd.LambdaTypeTree(tparams, body), tparams, body)

    def MatchTypeTree(bound: Tree, selector: Tree, cases: List[CaseDef])(using Context): MatchTypeTree =
        ta.assignType(untpd.MatchTypeTree(bound, selector, cases), bound, selector, cases)

    def TypeBoundsTree(lo: Tree, hi: Tree, alias: Tree = EmptyTree)(using Context): TypeBoundsTree =
        ta.assignType(untpd.TypeBoundsTree(lo, hi, alias), lo, hi, alias)

    def Bind(sym: Symbol, body: Tree)(using Context): Bind =
        ta.assignType(untpd.Bind(sym.name, body), sym)

    def BindTyped(sym: TermSymbol, tpe: Type)(using Context): Bind =
        """ A pattern corresponding to `sym: tpe`"""
        Bind(sym, Typed(Underscore(tpe), TypeTree(tpe)))

    def Alternative(trees: List[Tree])(using Context): Alternative =
        ta.assignType(untpd.Alternative(trees), trees)

    def UnApply(fun: Tree, implicits: List[Tree], patterns: List[Tree], proto: Type)(using Context): UnApply =
        assert(fun.isInstanceOf[RefTree] or fun.isInstanceOf[GenericApply])
        ta.assignType(untpd.UnApply(fun, implicits, patterns), proto)

    def ValDef(sym: TermSymbol, rhs: LazyTree = EmptyTree, inferred: Boolean = False)(using Context): ValDef =
        ta.assignType(untpd.ValDef(sym.name, TypeTree(sym.info, inferred), rhs), sym)

    def SyntheticValDef(name: TermName, rhs: Tree, flags: FlagSet = EmptyFlags)(using Context): ValDef =
        ValDef(newSymbol(ctx.owner, name, Synthetic | flags, rhs.tpe.widen, coord = rhs.span), rhs)

    def DefDef(sym: TermSymbol, paramss: List[List[Symbol]], resultType: Type, rhs: Tree)(using Context): DefDef =
        sym.setParamss(paramss)
        ta.assignType(
            untpd.DefDef(sym.name, local:
                paramss.map:
                    case TypeSymbols(params): params.map(param => TypeDef(param).withSpan(param.span))
                    case TermSymbols(params): params.map(param => ValDef(param).withSpan(param.span))
                    case _: unreachable()
            , TypeTree(resultType), rhs),
            sym
        )

    def DefDef(sym: TermSymbol, rhs: Tree = EmptyTree)(using Context): DefDef =
        ta.assignType(DefDef(sym, Function.const(rhs)), sym)

    def DefDef(sym: TermSymbol, rhsFn: List[List[Tree]] => Tree)(using Context): DefDef =
        """ A DefDef with given method symbol `sym`.
            @rhsFn  A function from parameter references
                    to the method's right-hand side.
            Parameter symbols are taken from the `rawParamss` field of `sym`, or
            are freshly generated if `rawParamss` is empty.
        """
        # Map method type `tp` with remaining parameters stored in rawParamss to
        # final result type and all (given or synthesized) parameters
        def recur(tp: Type, remaining: List[List[Symbol]]): (Type, List[List[Symbol]]) =
            match tp:
            case (tp: PolyType):
                val (tparams: List[TypeSymbol], remaining1) =
                    match remaining:
                    case tparams :: remaining1:
                        assert(tparams.hasSameLengthAs(tp.paramNames) and tparams.head.isType)
                        (tparams.asInstanceOf[List[TypeSymbol]], remaining1)
                    case nil: (newTypeParams(sym, tp.paramNames, EmptyFlags, tp.instantiateParamInfos(_)), Nil)
                val (rtp, paramss) = recur(tp.instantiate(tparams.map(_.typeRef)), remaining1)
                (rtp, tparams :: paramss)
            case (tp: MethodType):
                val previousParamRefs: mutable.ListBuffer[TermRef] | Null =
                    if tp.isParamDependent: mutable.ListBuffer[TermRef]() else: None

                def valueParam(name: TermName, origInfo: Type, isErased: Boolean): TermSymbol =
                    maybeImplicit =
                        if tp.isContextualMethod: Given
                        else if tp.isImplicitMethod: Implicit
                        else: EmptyFlags

                    maybeErased = if isErased: Erased else: EmptyFlags

                    def makeSym(info: Type) =
                        newSymbol(sym, name, TermParam | maybeImplicit | maybeErased, info, coord = sym.coord)

                    if previousParamRefs `ne` None:
                        sym = makeSym(origInfo.substParams(tp, previousParamRefs.toList))
                        previousParamRefs += sym.termRef
                        sym
                    else: makeSym(origInfo)
                end valueParam

                val (vparams: List[TermSymbol], remaining1) =
                    if tp.paramNames.isEmpty: (Nil, remaining)
                    else:
                        match remaining:
                        case vparams :: remaining1:
                            assert(vparams.hasSameLengthAs(tp.paramNames) and vparams.head.isTerm)
                            (vparams.asInstanceOf[List[TermSymbol]], remaining1)
                        case nil:
                            (tp.paramNames.lazyZip(tp.paramInfos).lazyZip(tp.paramErasureStatuses).map(valueParam), Nil)
                val (rtp, paramss) = recur(tp.instantiate(vparams.map(_.termRef)), remaining1)
                (rtp, vparams :: paramss)
            case _:
                assert(remaining.isEmpty)
                (tp.widenExpr, Nil)
        end recur

        val (rtp, paramss) = recur(sym.info, sym.rawParamss)
        DefDef(sym, paramss, rtp, rhsFn(paramss.nestedMap(ref)))
    end DefDef

    def TypeDef(sym: TypeSymbol)(using Context): TypeDef =
        ta.assignType(untpd.TypeDef(sym.name, TypeTree(sym.info)), sym)

    def ClassDef(cls: ClassSymbol, constr: DefDef, body: List[Tree], superArgs: List[Tree] = Nil, adaptVarargs: Boolean = False)(using Context): TypeDef =
        """ Create a class definition
            @param cls          the class symbol of the created class
            @param constr       its primary constructor
            @param body         the statements in its template
            @param superArgs    the arguments to pass to the superclass constructor
            @param adaptVarargs if true, allow matching a vararg superclass constructor
                                with a missing argument in superArgs, and synthesize an
                                empty repeated parameter in the supercall in this case.
                                Likewise, pass an empty repeated parameter to a parent
                                trait whose only parameter is a vararg.
        """
        val firstParent :: otherParents = (cls.info.parents: @unchecked)

        def adaptedArgs(parent: Type, args: List[Tree], ctpe: Type): List[Tree] =
            match ctpe:
            case (ctpe: PolyType): adaptedArgs(parent, args, ctpe.instantiate(parent.argTypes))
            case (ctpe: MethodType) if ctpe.paramInfos.length == args.length + 1:
                # last argument must be a vararg, otherwise isApplicable would have failed
                args :+ repeated(Nil, TypeTree(ctpe.paramInfos.last.argInfos.head, inferred = True))
            case _: args

        def parentCall(parent: Type, args: List[Tree]): Tree =
            parentConstr =
                match parent.applicableConstructors(args.tpes, adaptVarargs):
                case Nil:
                    assert(False, i"no applicable parent constructor of {parent} for supercall arguments {args}")
                case constr :: Nil: constr
                case _:
                    assert(False, i"multiple applicable parent constructors of {parent} for supercall arguments {args}")

            New(parent, parentConstr.asTerm, adaptedArgs(parent, args, parentConstr.info))

        superRef = if cls.`is`(Trait): TypeTree(firstParent) else: parentCall(firstParent, superArgs)

        def traitRef(parent: Type): Tree =
            parentCls = parent.classSymbol
            if adaptVarargs and parentCls.`is`(Trait) and parentCls.asClass.paramAccessors.exists(_.isTerm):
                parentCall(parent, Nil)
            else: TypeTree(parent)

        ClassDefWithParents(cls, constr, superRef :: otherParents.map(traitRef), body)
    end ClassDef

    def ClassDefWithParents(cls: ClassSymbol, constr: DefDef, parents: List[Tree], body: List[Tree])(using Context): TypeDef =
        selfType =
            if (cls.info `ne` NoType) and (cls.classInfo.selfInfo `ne` NoType): ValDef(newSelfSym(cls))
            else: EmptyValDef

        def isOwnTypeParam(stat: Tree) = stat.symbol.`is`(TypeParam) and stat.symbol.owner == cls
        bodyTypeParams = body `filter` isOwnTypeParam `map` (_.symbol)

        newTypeParams =
            [TypeDef(tparam) for tparam in cls.typeParams if not (bodyTypeParams `contains` tparam)]

        findLocalDummy = FindLocalDummyAccumulator(cls)
        localDummy = body.foldLeft(NoSymbol: Symbol)(findLocalDummy.apply).orElse(newLocalDummy(cls))

        impl =
            untpd.Template(constr, parents, Nil, selfType, newTypeParams ++ body).withType(localDummy.termRef)

        ta.assignType(untpd.TypeDef(cls.name, impl), cls)

    def AnonClass(parents: List[Type], termForwarders: List[(TermName, TermSymbol)], typeMembers: List[(TypeName, TypeBounds)], adaptVarargs: Boolean)(using Context): Block =
        """ An anonymous class

                new parents { termForwarders; typeAliases }

            @param parents        a non-empty list of class types
            @param termForwarders a non-empty list of forwarding definitions specified by their name
                                  and the definition they forward to.
            @param typeMembers    a possibly-empty list of type members specified by their name and their right hand side.
            @param adaptVarargs   if true, allow matching a vararg superclass constructor
                                  with a missing argument in superArgs, and synthesize an
                                  empty repeated parameter in the supercall in this case

            The class has the same owner as the first function in `termForwarders`.
            Its position is the union of all symbols in `termForwarders`.
        """
        AnonClass(termForwarders.head._2.owner, parents, termForwarders.map(_._2.span).reduceLeft(_ `union` _), adaptVarargs): cls =>
            def forwarder(name: TermName, fn: TermSymbol) =
                fwdMeth = fn.copy(cls, name, Synthetic | Method | Final).entered.asTerm
                for overridden in fwdMeth.allOverriddenSymbols:
                    if overridden.`is`(Extension): fwdMeth.setFlag(Extension)
                    if not overridden.`is`(Deferred): fwdMeth.setFlag(Override)
                DefDef(fwdMeth, ref(fn).appliedToArgss(_))

            typeDefs = typeMembers.map((name, info) => TypeDef(newSymbol(cls, name, Synthetic, info).entered))
            termForwarders.map((name, sym) => forwarder(name, sym)) ++ typeDefs

    def AnonClass(owner: Symbol, parents: List[Type], coord: Coord)(body: ClassSymbol => List[Tree])(using Context): Block =
        """ An anonymous class

                new parents { body }

           with the specified owner and position.
        """
        AnonClass(owner, parents, coord, adaptVarargs = False)(body)

    private def AnonClass(owner: Symbol, parents: List[Type], coord: Coord, adaptVarargs: Boolean)(body: ClassSymbol => List[Tree])(using Context): Block =
        parents1 =
            if (parents.head.classSymbol.`is`(Trait)):
                head = parents.head.parents.head
                if (head.isRef(defn.AnyClass)): defn.AnyRefType :: parents else: head :: parents
            else: parents

        var flags := Synthetic | Final
        if Feature.ccEnabled: flags |= CaptureChecked
        if Feature.magicEnabled: flags |= Magic
        cls = newNormalizedClassSymbol(owner, tpnme.ANON_CLASS, flags, parents1, coord = coord)
        constr = newConstructor(cls, Synthetic, Nil, Nil).entered
        cdef = ClassDef(cls, DefDef(constr), body(cls), Nil, adaptVarargs)
        Block(cdef :: Nil, New(cls.typeRef, Nil))

    def Import(expr: Tree, selectors: List[untpd.ImportSelector])(using Context): Import =
        ta.assignType(untpd.Import(expr, selectors), newImportSymbol(ctx.owner, expr))

    def Export(expr: Tree, selectors: List[untpd.ImportSelector])(using Context): Export =
        ta.assignType(untpd.Export(expr, selectors))

    def PackageDef(pid: RefTree, stats: List[Tree])(using Context): PackageDef =
        ta.assignType(untpd.PackageDef(pid, stats), pid)

    def Annotated(arg: Tree, annot: Tree)(using Context): Annotated =
        ta.assignType(untpd.Annotated(arg, annot), arg, annot)

    def Throw(expr: Tree)(using Context): Tree = ref(defn.throwMethod).appliedTo(expr)

    # ------ Making references ------------------------------------------------------

    def prefixIsElidable(tp: NamedType)(using Context): Boolean =
        typeIsElidable =
            match tp.prefix:
            case (pre: ThisType):
                tp.isType or pre.cls.isStaticOwner
                or tp.symbol.isParamOrAccessor and not pre.cls.`is`(Trait) and not tp.symbol.owner.`is`(Trait) and ctx.owner.enclosingClass == pre.cls
            # was ctx.owner.enclosingClass.derivesFrom(pre.cls) which was not tight enough
            # and was spuriously triggered in case inner class would inherit from outer one
            # eg anonymous TypeMap inside TypeMap.andThen
            case (pre: TermRef): pre.symbol.`is`(Module) and pre.symbol.isStatic
            case pre: pre `eq` NoPrefix

        typeIsElidable or tp.symbol.`is`(JavaStatic) or tp.symbol.hasAnnotation(defn.ScalaStaticAnnot)

    def needsSelect(tp: Type)(using Context): Boolean =
        match tp:
        case (tp: TermRef): not prefixIsElidable(tp)
        case _: False

    def needsIdent(tp: Type)(using Context): Boolean =
        match tp:
        case (tp: TermRef): tp.prefix `eq` NoPrefix
        case _: False

    def ref(tp: NamedType, needLoad: Boolean = True)(using Context): Tree =
        """ A tree representing the same reference as the given type"""
        if tp.isType: TypeTree(tp)
        else if prefixIsElidable(tp): Ident(tp)
        else if tp.symbol.`is`(Module) and ctx.owner.isContainedIn(tp.symbol.moduleClass):
            followOuterLinks(This(tp.symbol.moduleClass.asClass))
        else if tp.symbol.hasAnnotation(defn.ScalaStaticAnnot): Ident(tp)
        else:
            # Throw an error here if we detect a skolem to improve the error message in tests/neg/i8623.scala
            def checkNoSkolemInPrefix(pre: Type): Unit =
                match pre.dealias:
                case (pre: SkolemType):
                    raise TypeError(em"cannot construct a tree referring to {tp} because of skolem prefix {pre}")
                case (pre: TermRef): checkNoSkolemInPrefix(pre.prefix)
                case _: ()

            pre = tp.prefix
            checkNoSkolemInPrefix(tp)
            if pre.isSingleton: followOuterLinks(singleton(pre.dealias, needLoad)).select(tp)
            else:
                res = Select(TypeTree(pre), tp)
                if needLoad and not res.symbol.isStatic: raise TypeError(em"cannot establish a reference to {res}")
                res

    def ref(sym: Symbol)(using Context): Tree = ref(NamedType(sym.owner.thisType, sym.name, sym.denot))

    # Like `ref`, but avoids wrapping innermost module class references with This(),
    # instead mapping those to objects, so that the resulting trees can be used in
    # largest scope possible (method added for macros)
    def generalisedRef(sym: Symbol)(using Context): Tree =
        # Removes ThisType from inner module classes, replacing those with references to objects
        def simplifyThisTypePrefix(tpe: Type)(using Context): Type =
            match tpe:
            case ThisType(TypeRef(prefix, _) as tref) if tref.symbol.flags.`is`(Module):
                TermRef(simplifyThisTypePrefix(prefix), tref.symbol.companionModule)
            case TypeRef(prefix, designator): TypeRef(simplifyThisTypePrefix(prefix), designator)
            case _: tpe

        ref(NamedType(simplifyThisTypePrefix(sym.owner.thisType), sym.name, sym.denot))

    private def followOuterLinks(t: Tree)(using Context) =
        match t:
        case (t: This) if ctx.erasedTypes and not (t.symbol == ctx.owner.enclosingClass or t.symbol.isStaticOwner):
            # after erasure outer paths should be respected
            ExplicitOuter.OuterOps(ctx).path(toCls = t.tpe.classSymbol)
        case t: t

    def singleton(tp: Type, needLoad: Boolean = True)(using Context): Tree =
        match tp.dealias:
        case (tp: TermRef): ref(tp, needLoad)
        case (tp: ThisType): This(tp.cls)
        case SuperType(qual, _): singleton(qual, needLoad)
        case ConstantType(value): Literal(value)
        case (tp: SkolemType): raise TypeError(em"cannot construct a tree referring to skolem {tp}")

    def newArray(elemTpe: Type, returnTpe: Type, span: Span, dims: JavaSeqLiteral)(using Context): Tree =
        """ A tree representing a `newXYZArray` operation of the right
            kind for the given element type in `elemTpe`. No type arguments or
            `length` arguments are given.
        """
        elemClass = elemTpe.classSymbol
        def newArr = ref(defn.DottyArraysModule).select(defn.newArrayMethod).withSpan(span)
        if (not ctx.erasedTypes):
            assert(not TypeErasure.isGeneric(elemTpe), elemTpe)  #needs to be done during typer. See Applications.convertNewGenericArray
            newArr.appliedToTypeTrees(TypeTree(returnTpe) :: Nil).appliedToTermArgs(clsOf(elemTpe) :: clsOf(returnTpe) :: dims :: Nil).withSpan:
                span
        else: #[ after erasure ]# newArr.appliedToTermArgs(clsOf(elemTpe) :: clsOf(returnTpe) :: dims :: Nil).withSpan(span)

    def wrapArrayMethodName(elemtp: Type)(using Context): TermName =
        """ The wrapped array method name for an array of type elemtp"""
        elemCls = elemtp.classSymbol
        if (elemCls.isPrimitiveValueClass): nme.wrapXArray(elemCls.name)
        else if (elemCls.derivesFrom(defn.ObjectClass) and not elemCls.isNotRuntimeClass): nme.wrapRefArray
        else: nme.genericWrapArray

    def wrapArray(tree: Tree, elemtp: Type)(using Context): Tree =
        """ A tree representing a `wrapXYZArray(tree)` operation of the right
            kind for the given element type in `elemTpe`.
        """
        wrapper =
            ref(defn.getWrapVarargsArrayModule).select(wrapArrayMethodName(elemtp)).appliedToTypes:
                if elemtp.classSymbol.isPrimitiveValueClass: Nil else: elemtp :: Nil

        actualElem = wrapper.tpe.widen.firstParamTypes.head
        wrapper.appliedTo(tree.ensureConforms(actualElem))

    # ------ Creating typed equivalents of trees that exist only in untyped form -------

    def New(tp: Type, args: List[Tree])(using Context): Apply =
        """ new C(args), calling the primary constructor of C"""
        New(tp, tp.dealias.typeSymbol.primaryConstructor.asTerm, args)

    def New(tp: Type, constr: TermSymbol, args: List[Tree])(using Context): Apply =
        """ new C(args), calling given constructor `constr` of C"""
        targs = tp.argTypes
        tycon = tp.typeConstructor
        New(tycon).select(TermRef(tycon, constr)).appliedToTypes(targs).appliedToTermArgs(args)

    def ModuleDef(sym: TermSymbol, body: List[Tree])(using Context): tpd.Thicket =
        """ An object def

               object obs extends parents { decls }

            gets expanded to

               <module> val obj = new obj$
               <module> class obj$ extends parents { this: obj.type => decls }

            (The following no longer applies:
            What's interesting here is that the block is well typed
            (because class obj$ is hoistable), but the type of the `obj` val is
            not expressible. What needs to happen in general when
            inferring the type of a val from its RHS, is: if the type contains
            a class that has the val itself as owner, then that class
            is remapped to have the val's owner as owner. Remapping could be
            done by cloning the class with the new owner and substituting
            everywhere in the tree. We know that remapping is safe
            because the only way a local class can appear in the RHS of a val is
            by being hoisted outside of a block, and the necessary checks are
            done at this point already.

            On the other hand, for method result type inference, if the type of
            the RHS of a method contains a class owned by the method, this would be
            an error.)
        """
        modcls = sym.moduleClass.asClass
        constrSym = modcls.primaryConstructor `orElse` newDefaultConstructor(modcls).entered
        constr = DefDef(constrSym.asTerm, EmptyTree)
        clsdef = ClassDef(modcls, constr, body)
        valdef = ValDef(sym, New(modcls.typeRef).select(constrSym).appliedToNone)
        Thicket(valdef, clsdef)

    def Underscore(tp: Type)(using Context): Ident = untpd.Ident(nme.WILDCARD).withType(tp)
    """ A `_` with given type"""

    def defaultValue(tpe: Type)(using Context): Tree =
        tpw = tpe.widen
        if tpw.isRef(defn.IntClass): Literal(Constant(0))
        else if tpw.isRef(defn.LongClass): Literal(Constant((0: Long)))
        else if tpw.isRef(defn.BooleanClass): Literal(Constant(False))
        else if tpw.isRef(defn.CharClass): Literal(Constant(c'\u0000'))
        else if tpw.isRef(defn.FloatClass): Literal(Constant((0.0: Float)))
        else if tpw.isRef(defn.DoubleClass): Literal(Constant(0.0))
        else if tpw.isRef(defn.ByteClass): Literal(Constant(0.toByte))
        else if tpw.isRef(defn.ShortClass): Literal(Constant(0.toShort))
        else: nullLiteral.select(defn.Any_asInstanceOf).appliedToType(tpe)

    private class FindLocalDummyAccumulator(cls: ClassSymbol)(using Context) extends TreeAccumulator[Symbol]:
        def apply(sym: Symbol, tree: Tree)(using Context) =
            if (sym.exists): sym
            else if (tree.isDef):
                owner = tree.symbol.owner
                if (owner.isLocalDummy and owner.owner == cls): owner
                else if (owner == cls): foldOver(sym, tree)
                else: sym
            else: foldOver(sym, tree)

    def localOwner(tree: Tree)(using Context): Symbol =
        """ The owner to be used in a local context when traversing a tree"""
        sym = tree.symbol
        (if sym.`is`(PackageVal): sym.moduleClass else: sym).orElse(ctx.owner)

    def localCtx(tree: Tree)(using Context): Context = ctx.withOwner(localOwner(tree))
    """ The local context to use when traversing trees"""

    override val cpy: TypedTreeCopier = #[ Type ascription needed to pick up any new members in TreeCopier (currently there are none) ]# TypedTreeCopier()
    val cpyBetweenPhases: TimeTravellingTreeCopier = TimeTravellingTreeCopier()

    open class TypedTreeCopier extends TreeCopier:
        open def postProcess(tree: Tree, copied: untpd.Tree): copied.ThisTree[Type] =
            copied.withTypeUnchecked(tree.tpe)

        open def postProcess(tree: Tree, copied: untpd.MemberDef): copied.ThisTree[Type] =
            copied.withTypeUnchecked(tree.tpe)

        #[protected]# open val untpdCpy = untpd.cpy

        override open def Select(tree: Tree)(qualifier: Tree, name: Name)(using Context): Select =
            tree1 = untpdCpy.Select(tree)(qualifier, name)
            match tree:
            case (tree: Select) if qualifier.tpe `eq` tree.qualifier.tpe: tree1.withTypeUnchecked(tree.tpe)
            case _:
                val tree2: Select =
                    match tree.tpe:
                    case (tpe: NamedType):
                        qualType = qualifier.tpe.widenIfUnstable
                        if qualType.isExactlyNothing: tree1.withTypeUnchecked(tree.tpe)
                        else: tree1.withType(tpe.derivedSelect(qualType))
                    case _: tree1.withTypeUnchecked(tree.tpe)

                ConstFold.Select(tree2)

        override open def Apply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): Apply =
            tree1 = untpdCpy.Apply(tree)(fun, args)
            match tree:
            case (tree: Apply) if (fun.tpe `eq` tree.fun.tpe) and sameTypes(args, tree.args):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, fun, args)

        override open def TypeApply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): TypeApply =
            tree1 = untpdCpy.TypeApply(tree)(fun, args)
            match tree:
            case (tree: TypeApply) if (fun.tpe `eq` tree.fun.tpe) and sameTypes(args, tree.args):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, fun, args)

        override open def Literal(tree: Tree)(const: Constant)(using Context): Literal =
            ta.assignType(untpdCpy.Literal(tree)(const))

        override open def New(tree: Tree)(tpt: Tree)(using Context): New =
            ta.assignType(untpdCpy.New(tree)(tpt), tpt)

        override open def Typed(tree: Tree)(expr: Tree, tpt: Tree)(using Context): Typed =
            ta.assignType(untpdCpy.Typed(tree)(expr, tpt), tpt)

        override open def NamedArg(tree: Tree)(name: Name, arg: Tree)(using Context): NamedArg =
            ta.assignType(untpdCpy.NamedArg(tree)(name, arg), arg)

        override open def Assign(tree: Tree)(lhs: Tree, rhs: Tree)(using Context): Assign =
            ta.assignType(untpdCpy.Assign(tree)(lhs, rhs))

        override open def Block(tree: Tree)(stats: List[Tree], expr: Tree)(using Context): Block =
            tree1 = untpdCpy.Block(tree)(stats, expr)
            match tree:
            case (tree: Block) if (expr.tpe `eq` tree.expr.tpe) and (expr.tpe `eq` tree.tpe):
                # The last guard is a conservative check: if `tree.tpe` is different from `expr.tpe`, then
                # it was computed from widening `expr.tpe`, and tree transforms might cause `expr.tpe.widen`
                # to change even if `expr.tpe` itself didn't change, e.g:
                #     { val s = ...;  s }
                # If the type of `s` changed, then the type of the block might have changed, even though `expr.tpe`
                # will still be `TermRef(NoPrefix, s)`
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, stats, expr)

        override open def If(tree: Tree)(cond: Tree, thenp: Tree, elsep: Tree)(using Context): If =
            tree1 = untpdCpy.If(tree)(cond, thenp, elsep)
            match tree:
            case (tree: If) if (thenp.tpe `eq` tree.thenp.tpe) and (elsep.tpe `eq` tree.elsep.tpe) and ((tree.tpe `eq` thenp.tpe) or (tree.tpe `eq` elsep.tpe)):
                # The last guard is a conservative check similar to the one done in `Block` above,
                # if `tree.tpe` is not identical to the type of one of its branch, it might have been
                # computed from the widened type of the branches, so the same reasoning than
                # in `Block` applies.
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, thenp, elsep)

        override open def Closure(tree: Tree)(env: List[Tree], meth: Tree, tpt: Tree)(using Context): Closure =
            tree1 = untpdCpy.Closure(tree)(env, meth, tpt)
            match tree:
            case (tree: Closure) if sameTypes(env, tree.env) and (meth.tpe `eq` tree.meth.tpe) and (tpt.tpe `eq` tree.tpt.tpe):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, meth, tpt)

        override open def Match(tree: Tree)(selector: Tree, cases: List[CaseDef])(using Context): Match =
            tree1 = untpdCpy.Match(tree)(selector, cases)
            match tree:
            case (tree: Match) if sameTypes(cases, tree.cases): tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, selector, cases)

        override open def CaseDef(tree: Tree)(pat: Tree, guard: Tree, body: Tree)(using Context): CaseDef =
            tree1 = untpdCpy.CaseDef(tree)(pat, guard, body)
            match tree:
            case (tree: CaseDef) if body.tpe `eq` tree.body.tpe: tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, pat, body)

        override open def Labeled(tree: Tree)(bind: Bind, expr: Tree)(using Context): Labeled =
            ta.assignType(untpdCpy.Labeled(tree)(bind, expr))

        override open def Return(tree: Tree)(expr: Tree, `from`: Tree)(using Context): Return =
            ta.assignType(untpdCpy.Return(tree)(expr, `from`))

        override open def WhileDo(tree: Tree)(cond: Tree, body: Tree)(using Context): WhileDo =
            ta.assignType(untpdCpy.WhileDo(tree)(cond, body))

        override open def Try(tree: Tree)(expr: Tree, cases: List[CaseDef], finalizer: Tree)(using Context): Try =
            tree1 = untpdCpy.Try(tree)(expr, cases, finalizer)
            match tree:
            case (tree: Try) if (expr.tpe `eq` tree.expr.tpe) and sameTypes(cases, tree.cases):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, expr, cases)

        override open def Inlined(tree: Inlined)(call: Tree, bindings: List[MemberDef], expansion: Tree)(using Context): Inlined =
            tree1 = untpdCpy.Inlined(tree)(call, bindings, expansion)
            match tree:
            case (tree: Inlined) if sameTypes(bindings, tree.bindings) and (expansion.tpe `eq` tree.expansion.tpe):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, bindings, expansion)

        override open def SeqLiteral(tree: Tree)(elems: List[Tree], elemtpt: Tree)(using Context): SeqLiteral =
            tree1 = untpdCpy.SeqLiteral(tree)(elems, elemtpt)
            match tree:
            case (tree: SeqLiteral) if sameTypes(elems, tree.elems) and (elemtpt.tpe `eq` tree.elemtpt.tpe):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, elems, elemtpt)

        override open def Annotated(tree: Tree)(arg: Tree, annot: Tree)(using Context): Annotated =
            tree1 = untpdCpy.Annotated(tree)(arg, annot)
            match tree:
            case (tree: Annotated) if (arg.tpe `eq` tree.arg.tpe) and (annot `eq` tree.annot):
                tree1.withTypeUnchecked(tree.tpe)
            case _: ta.assignType(tree1, arg, annot)

        override open def If(tree: If)(cond: Tree = tree.cond, thenp: Tree = tree.thenp, elsep: Tree = tree.elsep)(using Context): If =
            If(tree: Tree)(cond, thenp, elsep)

        override open def Closure(tree: Closure)(env: List[Tree] = tree.env, meth: Tree = tree.meth, tpt: Tree = tree.tpt)(using Context): Closure =
            Closure(tree: Tree)(env, meth, tpt)

        override open def CaseDef(tree: CaseDef)(pat: Tree = tree.pat, guard: Tree = tree.guard, body: Tree = tree.body)(using Context): CaseDef =
            CaseDef(tree: Tree)(pat, guard, body)

        override open def Try(tree: Try)(expr: Tree = tree.expr, cases: List[CaseDef] = tree.cases, finalizer: Tree = tree.finalizer)(using Context): Try =
            Try(tree: Tree)(expr, cases, finalizer)

        open def TypeTree(tree: Tree)(inferred: Boolean)(using Context): TypeTree =
            match tree:
            case (tree: TypeTree) if tree.isInferred == inferred: tree
            case _: finalize(tree, tpd.TypeTree(tree.tpe, inferred))

    open class TimeTravellingTreeCopier extends TypedTreeCopier:
        override open def Apply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): Apply =
            match tree:
            case (tree: Apply) if (tree.fun `eq` fun) and (tree.args `eq` args) and tree.tpe.isInstanceOf[ConstantType] and isPureExpr(tree):
                tree
            case _: ta.assignType(untpdCpy.Apply(tree)(fun, args), fun, args)

        # Note: Reassigning the original type if `fun` and `args` have the same types as before
        # does not work here in general: The computed type depends on the widened function type, not
        # the function type itself. A tree transform may keep the function type the
        # same but its widened type might change.
        # However, we keep constant types of pure expressions. This uses the underlying assumptions
        # that pure functions yielding a constant will not change in later phases.

        override open def TypeApply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): TypeApply =
            ta.assignType(untpdCpy.TypeApply(tree)(fun, args), fun, args)

        # Same remark as for Apply

        override open def Closure(tree: Tree)(env: List[Tree], meth: Tree, tpt: Tree)(using Context): Closure =
            ta.assignType(untpdCpy.Closure(tree)(env, meth, tpt), meth, tpt)

        override open def Closure(tree: Closure)(env: List[Tree] = tree.env, meth: Tree = tree.meth, tpt: Tree = tree.tpt)(using Context): Closure =
            Closure(tree: Tree)(env, meth, tpt)

    override def skipTransform(tree: Tree)(using Context): Boolean = tree.tpe.isError

    extension [ThisTree <: tpd.Tree](tree: ThisTree):
        def isValue(using Context): Boolean = tree.isTerm and tree.tpe.widen.isValueType
        def isValueOrPattern(using Context): Boolean = tree.isValue or tree.isPattern
        def isValueType: Boolean = tree.isType and tree.tpe.isValueType

        def isInstantiation: Boolean =
            match tree:
            case Apply(Select(New(_), nme.CONSTRUCTOR), _): True
            case _: False

        def shallowFold[T](z: T)(op: (T, tpd.Tree) => T)(using Context): T =
            ShallowFolder(op).apply(z, tree)

        def deepFold[T](z: T)(op: (T, tpd.Tree) => T)(using Context): T = DeepFolder(op).apply(z, tree)

        def find[T](pred: tpd.Tree => Boolean)(using Context): Option[tpd.Tree] =
            shallowFold[Option[tpd.Tree]](`None`)((accum, tree) => if (pred(tree)): Some(tree) else: accum)

        def subst(`from`: List[Symbol], to: List[Symbol])(using Context): ThisTree =
            TreeTypeMap(substFrom = `from`, substTo = to).apply(tree)

        def changeOwner(`from`: Symbol, to: Symbol)(using Context): ThisTree =
            """ Change owner from `from` to `to`. If `from` is a weak owner, also change its
                owner to `to`, and continue until a non-weak owner is reached.
            """
            @tailrec def loop(`from`: Symbol, froms: List[Symbol], tos: List[Symbol]): ThisTree =
                if (`from`.isWeakOwner and not `from`.owner.isClass): loop(`from`.owner, `from` :: froms, to :: tos)
                else:
                    #println(i"change owner ${from :: froms}%, % ==> $tos of $tree")
                    TreeTypeMap(oldOwners = `from` :: froms, newOwners = tos).apply(tree)

            if (`from` == to): tree else: loop(`from`, Nil, to :: Nil)

        def changeNonLocalOwners(newOwner: Symbol)(using Context): Tree =
            """Set the owner of every definition in this tree which is not itself contained in this
               tree to be `newowner`
            """
            ownerAcc =
                new TreeAccumulator[immutable.Set[Symbol]]:
                    def apply(ss: immutable.Set[Symbol], tree: Tree)(using Context) =
                        match tree:
                        case (tree: DefTree):
                            sym = tree.symbol
                            if sym.exists and not sym.owner.`is`(Package): ss + sym.owner else: ss
                        case _: foldOver(ss, tree)

            owners = ownerAcc(immutable.Set.empty[Symbol], tree).toList
            newOwners = List.fill(owners.size)(newOwner)
            TreeTypeMap(oldOwners = owners, newOwners = newOwners).apply(tree)

        def changeOwnerAfter(`from`: Symbol, to: Symbol, trans: DenotTransformer)(using Context): ThisTree =
            """ After phase `trans`, set the owner of every definition in this tree that was formerly
                owned by `from` to `to`.
            """
            if (ctx.phase == trans.next):
                traverser =
                    new TreeTraverser:
                        def traverse(tree: Tree)(using Context) =
                            match tree:
                            case (tree: DefTree):
                                sym = tree.symbol
                                prevDenot = atPhase(trans)(sym.denot)
                                if (prevDenot.effectiveOwner == `from`.skipWeakOwner):
                                    d = sym.copySymDenotation(owner = to)
                                    d.installAfter(trans)
                                    d.transformAfter(trans, d => if (d.owner `eq` `from`): d.copySymDenotation(owner = to) else: d)
                                if (sym.isWeakOwner): traverseChildren(tree)
                            case _: traverseChildren(tree)

                traverser.traverse(tree)
                tree
            else: atPhase(trans.next)(changeOwnerAfter(`from`, to, trans))

        def select(name: Name)(using Context): Select =
            """ A select node with the given selector name and a computed type"""
            Select(tree, name)

        def select(name: Name, p: Symbol => Boolean)(using Context): Select =
            """ A select node with the given selector name such that the designated
                member satisfies predicate `p`. Useful for disambiguating overloaded members.
            """
            select(tree.tpe.member(name).suchThat(p).symbol)

        def select(tp: NamedType)(using Context): Select =
            """ A select node with the given type"""
            untpd.Select(tree, tp.name).withType(tp)

        def select(sym: Symbol)(using Context): Select =
            """ A select node that selects the given symbol. Note: Need to make sure this
                is in fact the symbol you would get when you select with the symbol's name,
                otherwise a data race may occur which would be flagged by -Yno-double-bindings.
            """
            tp =
                if (sym.isType):
                    assert(not sym.`is`(TypeParam))
                    TypeRef(tree.tpe, sym.asType)
                else: TermRef(tree.tpe, sym.name.asTermName, sym.denot.asSeenFrom(tree.tpe))

            untpd.Select(tree, sym.name).withType(tp)

        def selectWithSig(name: Name, sig: Signature, target: Name)(using Context): Tree =
            """ A select node with the given selector name and signature and a computed type"""
            untpd.SelectWithSig(tree, name, sig).withType(tree.tpe.select(name.asTermName, sig, target))

        def selectWithSig(sym: Symbol)(using Context): Tree =
            """ A select node with selector name and signature taken from `sym`.
                Note: Use this method instead of select(sym) if the referenced symbol
                might be overridden in the type of the qualifier prefix. See note
                on select(sym: Symbol).
            """
            selectWithSig(sym.name, sym.signature, sym.targetName)

        def appliedTo(arg: Tree)(using Context): Apply =
            """ A unary apply node with given argument: `tree(arg)`"""
            appliedToTermArgs(arg :: Nil)

        def appliedTo(arg: Tree, args: *Tree)(using Context): Apply =
            """ An apply node with given arguments: `tree(arg, args0, ..., argsN)`"""
            appliedToTermArgs(arg :: args.toList)

        def appliedToTermArgs(args: List[Tree])(using Context): Apply =
            """ An apply node with given argument list `tree(args(0), ..., args(args.length - 1))`"""
            Apply(tree, args)

        def appliedToVarargs(args: List[Tree], tpt: Tree)(using Context): Apply =
            """ An applied node that accepts only varargs as arguments"""
            appliedTo(repeated(args, tpt))

        def appliedToArgs(args: List[Tree])(using Context): GenericApply =
            """ An apply or type apply node with given argument list"""
            match args:
            case arg :: args1 if arg.isType: TypeApply(tree, args)
            case _: Apply(tree, args)

        def appliedToArgss(argss: List[List[Tree]])(using Context): Tree =
            """ The current tree applied to given argument lists:
                `tree (argss(0)) ... (argss(argss.length -1))`
            """
            argss.foldLeft(tree: Tree)(_.appliedToArgs(_))

        def appliedToNone(using Context): Apply = Apply(tree, Nil)
        """ The current tree applied to (): `tree()`"""

        def appliedToType(targ: Type)(using Context): Tree =
            """ The current tree applied to given type argument: `tree[targ]`"""
            appliedToTypes(targ :: Nil)

        def appliedToTypes(targs: List[Type])(using Context): Tree =
            """ The current tree applied to given type arguments: `tree[targ0, ..., targN]`"""
            appliedToTypeTrees(targs `map` (TypeTree(_)))

        def appliedToTypeTree(targ: Tree)(using Context): Tree =
            """ The current tree applied to given type argument: `tree[targ]`"""
            appliedToTypeTrees(targ :: Nil)

        def appliedToTypeTrees(targs: List[Tree])(using Context): Tree =
            """ The current tree applied to given type argument list: `tree[targs(0), ..., targs(targs.length - 1)]`"""
            if targs.isEmpty: tree
            else:
                match tree:
                case Block(stmts, expr) if stmts.nonEmpty: Block(stmts, TypeApply(expr, targs))
                case _: TypeApply(tree, targs)

        def ensureApplied(using Context): Tree =
            """ Apply to `()` unless tree's widened type is parameterless"""
            if (tree.tpe.widen.isParameterless): tree else: tree.appliedToNone

        def equal(that: Tree)(using Context): Tree =
            """ `tree == that`"""
            if (that.tpe.widen.isRef(defn.NothingClass)): Literal(Constant(False))
            else: applyOverloaded(tree, nme.EQ, that :: Nil, Nil, defn.BooleanType)

        def isInstance(tp: Type)(using Context): Tree =
            """ `tree.isInstanceOf[tp]`, with special treatment of singleton types"""
            match tp.dealias:
            case ConstantType(c) if c.tag == StringTag: singleton(tp).equal(tree)
            case (tp: SingletonType):
                if tp.widen.derivesFrom(defn.ObjectClass):
                    tree.ensureConforms(defn.ObjectType).select(defn.Object_eq).appliedTo(singleton(tp))
                else: singleton(tp).equal(tree)
            case _: tree.select(defn.Any_isInstanceOf).appliedToType(tp)

        def asInstance(tp: Type)(using Context): Tree =
            """ tree.asInstanceOf[`tp`]"""
            assert(tp.isValueType, i"bad cast: {tree}.asInstanceOf[{tp}]")
            tree.select(defn.Any_asInstanceOf).appliedToType(tp)

        def cast(tp: Type)(using Context): Tree = cast(TypeTree(tp))
        """ cast tree to `tp`, assuming no exception is raised, i.e the operation is pure"""

        def cast(tpt: TypeTree)(using Context): Tree =
            """ cast tree to `tp`, assuming no exception is raised, i.e the operation is pure"""
            assert(tpt.tpe.isValueType, i"bad cast: {tree}.asInstanceOf[{tpt}]")
            tree.select(if (ctx.erasedTypes): defn.Any_asInstanceOf else: defn.Any_typeCast).appliedToTypeTree:
                tpt

        def ensureConforms(tp: Type)(using Context): Tree =
            """ cast `tree` to `tp` (or its box/unbox/cast equivalent when after
                erasure and value and non-value types are mixed),
                unless tree's type already conforms to `tp`.
            """
            if (tree.tpe <:< tp): tree
            else if (not ctx.erasedTypes): cast(tp)
            else: Erasure.Boxing.adaptToType(tree, tp)

        def testNotNull(using Context): Tree =
            """ `tree ne null` (might need a cast to be type correct)"""
            # If the receiver is of type `Nothing` or `Null`, add an ascription or cast
            # so that the selection succeeds.
            # e.g. `null.ne(null)` doesn't type, but `(null: AnyRef).ne(null)` does.
            receiver =
                if tree.tpe.isBottomType:
                    if ctx.mode.`is`(Mode.SafeNulls): tree.cast(defn.AnyRefType)
                    else: Typed(tree, TypeTree(defn.AnyRefType))
                else: tree.ensureConforms(defn.ObjectType)

            # also need to cast the null literal to AnyRef in explicit nulls
            nullLit = if ctx.mode.`is`(Mode.SafeNulls): nullLiteral.cast(defn.AnyRefType) else: nullLiteral
            receiver.select(defn.Object_ne).appliedTo(nullLit).withSpan(tree.span)

        def wildcardToDefault(using Context): Tree =
            """ If inititializer tree is `_`, the default value of its type,
                otherwise the tree itself.
            """
            if (isWildcardArg(tree)): defaultValue(tree.tpe) else: tree

        def `and`(that: Tree)(using Context): Tree =
            """ `this && that`, for boolean trees `this`, `that`"""
            tree.select(defn.Boolean_&&).appliedTo(that)

        def `or`(that: Tree)(using Context): Tree =
            """ `this || that`, for boolean trees `this`, `that`"""
            tree.select(defn.Boolean_||).appliedTo(that)

        def becomes(rhs: Tree)(using Context): Tree =
            """ The translation of `tree = rhs`.
                This is either the tree as an assignment, or a setter call.
            """
            sym = tree.symbol
            if (sym.`is`(Method)):
                setter =
                    sym.setter.orElse:
                        assert(sym.name.isSetterName and sym.info.firstParamTypes.nonEmpty, sym)
                        sym

                setterAppliedTo(setter, rhs)
            else: Assign(tree, rhs)

        def setterAppliedTo(setter: Symbol, rhs: Tree)(using Context): Tree =
            qual =
                match tree:
                case (id: Ident): desugarIdentPrefix(id)
                case Select(qual, _): qual

            qual.select(setter).appliedTo(rhs)

        def annotated(annot: Tree)(using Context): Tree =
            """ tree @annot

                works differently for type trees and term trees
            """
            if (tree.isTerm): Typed(tree, TypeTree(AnnotatedType(tree.tpe.widenIfUnstable, Annotation(annot))))
            else: Annotated(tree, annot)

        def outerSelect(levels: Int, tp: Type)(using Context): Tree =
            """ A synthetic select with that will be turned into an outer path by ExplicitOuter.
                @param levels  How many outer levels to select
                @param tp      The type of the destination of the outer path.
            """
            untpd.Select(tree, OuterSelectName(EmptyTermName, levels)).withType(SkolemType(tp))

        def underlyingArgument(using Context): Tree =
            """ Replace Inlined nodes and InlineProxy references to underlying arguments"""
            mapToUnderlying =
                new MapToUnderlying:
                    override #[protected]# def skipLocal(sym: Symbol): Boolean =
                        """ Should get the rhs of this binding
                            Returns true if the symbol is a val or def generated by eta-expansion/inline
                        """
                        sym.isOneOf(InlineProxy | Synthetic)

            mapToUnderlying.transform(tree)

        def underlying(using Context): Tree = MapToUnderlying().transform(tree)
        """ Replace Ident nodes references to the underlying tree that defined them"""

        def bindTypeSymbols(using Context): List[TypeSymbol] =
            """ Collect all the TypeSymbol's of the type Bind nodes in the tree."""
            tree.collectSubTrees:
                case (b: Bind) if b.isType: b.symbol.asType

        # --- Higher order traversal methods -------------------------------

        def foreachSubTree(f: Tree => Unit)(using Context): Unit =
            """ Apply `f` to each subtree of this tree"""
            traverser =
                new TreeTraverser:
                    def traverse(tree: Tree)(using Context) = foldOver(f(tree), tree)

            traverser.traverse(tree)

        def existsSubTree(p: Tree => Boolean)(using Context): Boolean =
            """ Is there a subtree of this tree that satisfies predicate `p`?"""
            acc =
                new TreeAccumulator[Boolean]:
                    def apply(x: Boolean, t: Tree)(using Context) = x or p(t) or foldOver(x, t)

            acc(False, tree)

        def filterSubTrees(f: Tree => Boolean)(using Context): List[Tree] =
            """ All subtrees of this tree that satisfy predicate `p`."""
            buf = mutable.ListBuffer[Tree]()
            foreachSubTree(tree => if (f(tree)): buf += tree)
            buf.toList

        def collectSubTrees[A](f: PartialFunction[Tree, A])(using Context): List[A] =
            buf = mutable.ListBuffer.empty[A]
            foreachSubTree(f.runWith(buf += _)(_))
            buf.toList

        def setDefTree(using Context): ThisTree =
            """ Set this tree as the `defTree` of its symbol and return this tree"""
            sym = tree.symbol
            if (sym.exists): sym.defTree := tree
            tree

        def setDefTree(sym: Symbol)(using Context): ThisTree =
            """ Same as above, but when you already have `tree.symbol`"""
            if (sym.exists): sym.defTree := tree
            tree

        def ensureHasSym(sym: Symbol)(using Context): Symbol =
            """ Make sure tree has given symbol. This is called when typing or unpickling
                a ValDef or DefDef. It turns out that under very rare circumstances the symbol
                computed for a tree is not correct. The only known test case is i21755.scala.
                Here we have a self type that mentions a supertype as well as a type parameter
                upper-bounded by the current class and it turns out that we compute the symbol
                for a member method (named `root` in this case) in a subclass to be the
                corresponding symbol in the superclass. It is not known what are the precise
                conditions where this happens, but my guess would be that it's connected to the
                recursion in the self type.
                As an optimization, returns the symbol.
            """
            treeSym = tree.symbol
            if sym.exists and sym != treeSym:
                typr.println(i"correcting definition symbol from {treeSym.showLocated} to {sym.showLocated}")
                tree.overwriteType(NamedType(sym.owner.thisType, sym.name, sym.denot))
            treeSym

        def etaExpandCFT(using Context): Tree =
            def expand(target: Tree, tp: Type)(using Context): Tree =
                match tp:
                case defn.ContextFunctionType(argTypes, resType):
                    anonFun =
                        newAnonFun(
                            ctx.owner,
                            MethodType.companion(isContextual = True)(argTypes, resType),
                            coord = ctx.owner.coord
                        )

                    def lambdaBody(refss: List[List[Tree]]) =
                        expand(target.select(nme.apply).appliedToArgss(refss), resType)(using ctx.withOwner(anonFun))

                    Closure(anonFun, lambdaBody)
                case _: target

            expand(tree, tree.tpe.widen)

    extension (trees: List[Tree]):
        inline def flattenedMapConserve(inline f: Tree => Tree): List[Tree] =
            """ Equivalent (but faster) to

                  flatten(trees.mapConserve(op))

                assuming that `trees` does not contain `Thicket`s to start with.
            """
            @tailrec def loop(mapped: mutable.ListBuffer[Tree] | Null, unchanged: List[Tree], pending: List[Tree]): List[Tree] =
                if pending.isEmpty: if mapped == None: unchanged else: mapped.prependToList(unchanged)
                else:
                    head0 = pending.head
                    head1 = f(head0)
                    if head1 `eq` head0: loop(mapped, unchanged, pending.tail)
                    else:
                        buf = if mapped == None: new mutable.ListBuffer[Tree] else: mapped
                        var xc := unchanged
                        while xc `ne` pending:
                            buf += xc.head
                            xc := xc.tail
                        match head1:
                        case Thicket(elems1): buf ++= elems1
                        case _: buf += head1
                        tail0 = pending.tail
                        loop(buf, tail0, tail0)

            loop(None, trees, trees)

        inline def mapStatements[T](exprOwner: Symbol, inline op: Tree => Context ?=> Tree, inline wrapResult: List[Tree] => Context ?=> T)(using Context): T =
            """ Transform statements while maintaining import contexts and expression contexts
                in the same way as Typer does. The code addresses additional concerns:
                 - be tail-recursive where possible
                 - don't re-allocate trees where nothing has changed
            """
            @tailrec def loop(mapped: mutable.ListBuffer[Tree] | Null, unchanged: List[Tree], pending: List[Tree])(using Context): T =
                match pending:
                case stat :: rest:
                    statCtx =
                        match stat:
                        case (_: DefTree) | (_: ImportOrExport): ctx
                        case _: ctx.exprContext(stat, exprOwner)

                    stat1 = op(stat)(using statCtx)

                    restCtx =
                        match stat:
                        case (stat: Import): ctx.importContext(stat, stat.symbol)
                        case _: ctx

                    if stat1 `eq` stat: loop(mapped, unchanged, rest)(using restCtx)
                    else:
                        buf = if mapped == None: new mutable.ListBuffer[Tree] else: mapped
                        var xc := unchanged
                        while xc `ne` pending:
                            buf += xc.head
                            xc := xc.tail
                        match stat1:
                        case Thicket(stats1): buf ++= stats1
                        case _: buf += stat1
                        loop(buf, rest, rest)(using restCtx)
                case nil: wrapResult(if mapped == None: unchanged else: mapped.prependToList(unchanged))

            loop(None, trees, trees)
        end mapStatements

    open class TreeMapWithPreciseStatContexts(cpy: TreeCopier = tpd.cpy) extends TreeMap(cpy):
        """ A treemap that generates the same contexts as the original typer for statements.
            This means:
              - statements that are not definitions get the exprOwner as owner
              - imports are reflected in the contexts of subsequent statements
        """
        open def transformStats[T](trees: List[Tree], exprOwner: Symbol, wrapResult: List[Tree] => Context ?=> T)(using Context): T =
            trees.mapStatements(exprOwner, transform(_), wrapResult)

        override def transformStats(trees: List[Tree], exprOwner: Symbol)(using Context): List[Tree] =
            transformStats(trees, exprOwner, sameStats)

        override open def transformBlock(blk: Block)(using Context) =
            transformStats(blk.stats, ctx.owner, stats1 => ctx ?=> cpy.Block(blk)(stats1, transform(blk.expr)))

    val sameStats: List[Tree] => Context ?=> List[Tree] = stats => stats

    private class MapToUnderlying extends TreeMap:
        """ Map Inlined nodes, NamedArgs, Blocks with no statements and local references to underlying arguments.
            Also drops Inline and Block with no statements.
        """
        override def transform(tree: Tree)(using Context): Tree =
            match tree:
            case (tree: Ident) if isBinding(tree.symbol) and skipLocal(tree.symbol) and not tree.symbol.`is`(Module):
                match tree.symbol.defTree:
                case (defTree: ValOrDefDef):
                    rhs = defTree.rhs
                    assert(not rhs.isEmpty)
                    transform(rhs)
                case _: tree
            case Inlined(_, Nil, arg): transform(arg)
            case Block(Nil, arg): transform(arg)
            case NamedArg(_, arg): transform(arg)
            case tree: super.transform(tree)

        #[protected]# def skipLocal(sym: Symbol): Boolean = True
        """ Should get the rhs of this binding"""

        private def isBinding(sym: Symbol)(using Context): Boolean =
            """ Is this a symbol that of a local val or parameterless def for which we could get the rhs"""
            sym.isTerm and not sym.`is`(Param) and not sym.owner.isClass
            and not (sym.`is`(Method) and sym.info.isInstanceOf[MethodOrPoly])
        # if is a method it is parameterless

    abstract class TreeTraverserWithPreciseImportContexts extends TreeTraverser:
        """ A tree traverser that generates the same import contexts as original typer for statements.
            TODO: Should we align TreeMapWithPreciseStatContexts and also keep track of exprOwners?
        """
        override open def apply(x: Unit, trees: List[Tree])(using Context): Unit =
            def recur(trees: List[Tree]): Unit =
                match trees:
                case (imp: Import) :: rest: traverse(rest)(using ctx.importContext(imp, imp.symbol))
                case tree :: rest:
                    traverse(tree)
                    traverse(rest)
                case Nil: ()

            recur(trees)
    end TreeTraverserWithPreciseImportContexts

    extension (xs: List[tpd.Tree]):
        def tpes: List[Type] =
            match xs:
            case x :: xs1: x.tpe :: xs1.tpes
            case nil: Nil

    trait TreeProvider:
        """ A trait for loaders that compute trees. Currently implemented just by DottyUnpickler."""
        #[protected]# def computeRootTrees(using Context): List[Tree]
        private var myTrees: List[Tree] | Null := None

        open def rootTrees(using Context): List[Tree] =
            """ Get trees defined by this provider. Cache them if -Yretain-trees is set."""
            if (ctx.settings.YretainTrees.value): initialize(myTrees, myTrees := _, computeRootTrees)
            else: computeRootTrees

        open def tree(using Context): Tree =
            """ Get first tree defined by this provider, or EmptyTree if none exists"""
            rootTrees.headOption.getOrElse(EmptyTree)

        open def mightContain(id: String)(using Context): Boolean = True
        """ Is it possible that the tree to load contains a definition of or reference to `id`?"""

    # convert a numeric with a toXXX method
    def primitiveConversion(tree: Tree, numericCls: Symbol)(using Context): Tree =
        mname = termName("to" + numericCls.name.toString)
        conversion = tree.tpe.member(mname)
        if conversion.symbol.exists: tree.select(conversion.symbol.termRef).ensureApplied
        else if tree.tpe.widen.isRef(numericCls): tree
        else:
            report.warning:
                em"conversion from {tree.tpe.widen} to {numericCls.typeRef} will always fail at runtime."
            Throw(New(defn.ClassCastExceptionClass.typeRef, Nil)).withSpan(tree.span)

    def clsOf(tp: Type)(using Context): Tree =
        """ A tree that corresponds to `Predef.classOf[$tp]` in source"""
        if ctx.erasedTypes and not tp.isRef(defn.UnitClass): Literal(Constant(TypeErasure.erasure(tp)))
        else: Literal(Constant(tp))

    @tailrec def sameTypes(trees: List[tpd.Tree], trees1: List[tpd.Tree]): Boolean =
        if trees `eq` trees1: True
        else if trees.isEmpty: trees1.isEmpty
        else if trees1.isEmpty: trees.isEmpty
        else: (trees.head.tpe `eq` trees1.head.tpe) and sameTypes(trees.tail, trees1.tail)

    def letBindUnless(level: TreeInfo.PurityLevel, tree: Tree)(within: Tree => Tree)(using Context): Tree =
        """ If `tree`'s purity level is less than `level`, let-bind it so that it gets evaluated
            only once. I.e. produce a

               { val x = 'tree ;  ~within('x) }

            instead of otherwise

               ~within('tree)
        """
        if (exprPurity(tree) >= level): within(tree)
        else:
            vdef = SyntheticValDef(TempResultName.fresh(), tree)
            Block(vdef :: Nil, within(Ident(vdef.namedType)))

    def evalOnce(tree: Tree)(within: Tree => Tree)(using Context): Tree =
        """ Let bind `tree` unless `tree` is at least idempotent"""
        letBindUnless(TreeInfo.Idempotent, tree)(within)

    def runtimeCall(name: TermName, args: List[Tree])(using Context): Tree =
        Ident(defn.ScalaRuntimeModule.requiredMethod(name).termRef).appliedToTermArgs(args)

    object MaybePoly:
        """ An extractor that pulls out type arguments"""
        def unapply(tree: Tree): Option[(Tree, List[Tree])] =
            match tree:
            case TypeApply(tree, targs): Some(tree, targs)
            case _: Some(tree, Nil)

    object TypeArgs:
        def unapply(ts: List[Tree]): Option[List[Tree]] =
            if ts.nonEmpty and ts.head.isType: Some(ts) else: `None`

    def splitArgs(argss: List[List[Tree]]): (List[Tree], List[List[Tree]]) =
        """ Split argument clauses into a leading type argument clause if it exists and
            remaining clauses
        """
        match argss:
        case TypeArgs(targs) :: argss1: (targs, argss1)
        case _: (Nil, argss)

    def joinArgs(targs: List[Tree], argss: List[List[Tree]]): List[List[Tree]] =
        if targs.isEmpty: argss else: targs :: argss

    private val InlinedCalls = Property.Key[List[Tree]]()
    """ A key to be used in a context property that tracks enclosing inlined calls"""

    private val InlinedTrees = Property.Key[Counter]()
    """ A key to be used in a context property that tracks the number of inlined trees"""

    class Counter:
        var count: Int := 0

    override def inlineContext(tree: Inlined)(using Context): Context =
        """ Record an enclosing inlined call.
            EmptyTree calls (for parameters) cancel the next-enclosing call in the list instead of being added to it.
            We assume parameters are never nested inside parameters.
        """
        # We assume enclosingInlineds is already normalized, and only process the new call with the head.
        oldIC = enclosingInlineds

        newIC =
            if tree.inlinedFromOuterScope:
                match oldIC:
                case t1 :: ts2: ts2
                case _: oldIC
            else: tree.call :: oldIC

        ctx1 = ctx.fresh.setProperty(InlinedCalls, newIC)
        if oldIC.isEmpty: ctx1.setProperty(InlinedTrees, new Counter) else: ctx1

    def enclosingInlineds(using Context): List[Tree] =
        """ All enclosing calls that are currently inlined, from innermost to outermost."""
        ctx.property(InlinedCalls).getOrElse(Nil)

    def addInlinedTrees(n: Int)(using Context): Unit =
        """ Record inlined trees"""
        ctx.property(InlinedTrees).foreach(_.count += n)

    def reachedInlinedTreesLimit(using Context): Boolean =
        """ Check if the limit on the number of inlined trees has been reached"""
        match ctx.property(InlinedTrees):
        case Some(c): c.count > ctx.settings.XmaxInlinedTrees.value
        case `None`: False

    def sourceFile(call: Tree)(using Context): SourceFile = call.symbol.source
    """ The source file where the symbol of the `inline` method referred to by `call`
        is defined
    """

    def desugarIdent(tree: Ident)(using Context): RefTree =
        """ Desugar identifier into a select node. Return the tree itself if not possible"""
        qual = desugarIdentPrefix(tree)
        if (qual.isEmpty): tree else: qual.select(tree.symbol)

    def desugarIdentPrefix(tree: Ident)(using Context): Tree =
        """ Recover identifier prefix (e.g. this) if it exists"""
        match tree.tpe:
        case TermRef(prefix: TermRef, _):
            match prefix.info:
            case (mt: MethodType) if mt.paramInfos.isEmpty and mt.resultType.typeSymbol.`is`(Module):
                ref(mt.resultType.typeSymbol.sourceModule)
            case _:
                psym = prefix.symbol
                if ctx.erasedTypes and psym.`is`(Module) and psym.isStatic:
                    # After erasure (i.e. when generating code), reference a statically
                    # reachable module through its own (static) path rather than through
                    # `prefix`, whose own prefix may be a `this` that is not addressable here --
                    # e.g. when the module is reached via the self type of a trait, `prefix` is
                    # `Trait.this.Module`, and building an outer path to `Trait.this` fails.
                    # The simplification is only sound for code generation, so it is guarded by
                    # `ctx.erasedTypes` to leave earlier purity/stability analysis untouched.
                    # See i24936.
                    ref(psym)
                else: ref(prefix)
        case TermRef(prefix: ThisType, _): This(prefix.cls)
        case _: EmptyTree

    def importedSymbols(expr: Tree, name: Name)(using Context): List[Symbol] =
        """The symbols that are imported with `expr.name`

           @param expr The base of the import statement
           @param name The name that is being imported.
           @return All the symbols that would be imported with `expr.name`.
        """
        def lookup(name: Name): Symbol = expr.tpe.member(name).symbol

        symbols =
            List(
                lookup(name.toTermName),
                lookup(name.toTypeName),
                lookup(name.moduleClassName),
                lookup(name.sourceModuleName)
            )

        symbols.map(_.sourceSymbol).filter(_.exists).distinct

    def importedSymbols(imp: ImportOrExport, selectorPredicate: untpd.ImportSelector => Boolean = util.common.alwaysTrue)(using Context): List[Symbol] =
        """All the symbols that are imported by the first selector of `imp` that matches
           `selectorPredicate`.

           @param imp The import statement to analyze
           @param selectorPredicate A test to find the selector to use.
           @return The symbols imported.
        """
        match imp.selectors.find(selectorPredicate):
        case Some(sel): importedSymbols(imp.expr, sel.name)
        case _: Nil

    def importSelections(imp: Import)(using Context): List[Select] =
        """The list of select trees that resolve to the same symbols as the ones that are imported
           by `imp`.
        """
        def imported(sym: Symbol, id: untpd.Ident, rename: Option[untpd.Ident]): List[Select] =
            # Give a zero-extent position to the qualifier to prevent it from being included several
            # times in results in the language server.
            noPosExpr = focusPositions(imp.expr)
            selectTree = Select(noPosExpr, sym.name).withSpan(id.span)
            match rename:
            case `None`: selectTree :: Nil
            case Some(rename):
                # Get the type of the symbol that is actually selected, and construct a select
                # node with the new name and the type of the real symbol.
                name = if (sym.name.isTypeName): rename.name.toTypeName else: rename.name
                actual = Select(noPosExpr, sym.name)
                renameTree = Select(noPosExpr, name).withSpan(rename.span).withType(actual.tpe)
                selectTree :: renameTree :: Nil

        imp.selectors.flatMap: sel =>
            if sel.isWildcard: Nil
            else:
                renamedOpt =
                    match sel.renamed:
                    case (renamed: untpd.Ident): Some(renamed)
                    case untpd.EmptyTree: `None`

                importedSymbols(imp.expr, sel.name).flatMap(sym => imported(sym, sel.imported, renamedOpt))

    def tupleTree(elems: List[Tree])(using Context): Tree =
        """ Creates the tuple containing the given elements"""
        arity = elems.length
        if arity == 0: ref(defn.EmptyTupleModule)
        else if arity <= Definitions.MaxTupleArity:
            # TupleN[elem1Tpe, ...](elem1, ...)
            ref(defn.TupleType(arity).nn.typeSymbol.companionModule).select(nme.apply).appliedToTypes(elems.map(_.tpe.widenIfUnstable)).appliedToArgs:
                elems
        else:
            # TupleXXL.apply(elems*) // TODO add and use Tuple.apply(elems*) ?
            ref(defn.TupleXXLModule).select(nme.apply).appliedToVarargs(elems.map(_.asInstance(defn.ObjectType)), TypeTree(defn.ObjectType)).asInstance:
                defn.tupleType(elems.map(elem => elem.tpe.widenIfUnstable))

    def tupleTypeTree(elems: List[Tree])(using Context): Tree =
        """ Creates the tuple type tree representation of the type trees in `ts`"""
        arity = elems.length
        if arity <= Definitions.MaxTupleArity:
            tupleTp = defn.TupleType(arity)
            if tupleTp != None: AppliedTypeTree(TypeTree(tupleTp), elems) else: nestedPairsTypeTree(elems)
        else: nestedPairsTypeTree(elems)

    def nestedPairsTypeTree(ts: List[Tree])(using Context): Tree =
        """ Creates the nested pairs type tree representation of the type trees in `ts`"""
        ts.foldRight[Tree](TypeTree(defn.EmptyTupleModule.termRef)): (x, acc) =>
            AppliedTypeTree(TypeTree(defn.PairClass.typeRef), x :: acc :: Nil)

    def hkNestedPairsTypeTree(ts: List[Tree])(using Context): Tree =
        """ Creates the nested higher-kinded pairs type tree representation of the type trees in `ts`"""
        ts.foldRight[Tree](TypeTree(defn.QuoteMatching_KNil.typeRef)): (x, acc) =>
            AppliedTypeTree(TypeTree(defn.QuoteMatching_KCons.typeRef), x :: acc :: Nil)

    private def focusPositions(tree: Tree)(using Context): Tree =
        """ Replaces all positions in `tree` with zero-extent positions"""
        transformer =
            new tpd.TreeMap:
                override def transform(tree: Tree)(using Context): Tree =
                    super.transform(tree).withSpan(tree.span.focus)

        transformer.transform(tree)

    def repeated(trees: List[Tree], tpt: Tree)(using Context): Tree =
        """ Convert a list of trees to a vararg-compatible tree.
            Used to make arguments for methods that accept varargs.
        """
        ctx.typeAssigner.arrayToRepeated(JavaSeqLiteral(trees, tpt))

    def repeatedSeq(trees: List[Tree], tpt: Tree)(using Context): Tree =
        """ Convert a list of trees to a vararg-compatible tree represented as SeqLiteral."""
        ctx.typeAssigner.seqToRepeated(SeqLiteral(trees, tpt))

    def mkList(trees: List[Tree], tpt: Tree)(using Context): Tree =
        """ Create a tree representing a list containing all
            the elements of the argument list. A "list of tree to
            tree of list" conversion.

            @param trees  the elements the list represented by
                          the resulting tree should contain.
            @param tpt    the type of the elements of the resulting list.
        """
        ref(defn.ListModule).select(nme.apply).appliedToTypeTree(tpt).appliedToVarargs(trees, tpt)

    #[protected]# def funProto(args: List[Tree], resType: Type)(using Context) =
        ProtoTypes.FunProtoTyped(args, resType)(ctx.typer, ApplyKind.Regular)
