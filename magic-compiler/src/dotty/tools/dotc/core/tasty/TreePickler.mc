# package dotty.tools
# package dotc
# package core
# package tasty
from .TypeErrors import TypeError
from .dotty.tools.tasty.TastyFormat import *
from .dotty.tools.tasty.besteffort.BestEffortTastyFormat import ERRORtype
from .dotty.tools.tasty.TastyBuffer import *
from .ast.Trees import *
from .ast import untpd, tpd
from .Contexts import *
from .Symbols import *
from .Types import *
from .Names import *
from .Constants import *
from .Decorators import *
from .Annotations import *
from .Flags import *
from .Comments import Comment, docCtx
from .NameKinds import *
from .StdNames import nme
from .config import Config
from .config.Feature import sourceVersion
from .collection import mutable
from .reporting import Profile
from .dotty.tools.tasty.TastyFormat import ASTsSection
from scala.util.control import NonFatal

open class TreePickler(pickler: TastyPickler, attributes: Attributes):
    open val buf: TreeBuffer = new TreeBuffer
    pickler.newSection(ASTsSection, buf)
    from .buf import *
    from .pickler.nameBuffer import nameIndex
    from .tpd import *
    private val symRefs = Symbols.MutableSymbolMap[Addr](256)
    private val forwardSymRefs = Symbols.MutableSymbolMap[List[Addr]]()
    private val pickledTypes = util.EqHashMap[Type, Addr]()

    private val annotTrees = util.EqHashMap[untpd.MemberDef, mutable.ListBuffer[Tree]]()
    """ A list of annotation trees for every member definition, so that later
        parallel position pickling does not need to access and force symbols.
    """

    private val annotatedTypeTrees = mutable.ListBuffer.empty[Tree]
    """ A set of annotation trees appearing in annotated types."""

    private val docStrings = util.EqHashMap[untpd.MemberDef, Comment]()
    """ A map from member definitions to their doc comments, so that later
        parallel comment pickling does not need to access symbols of trees (which
        would involve accessing symbols of named types and possibly changing phases
        in doing so).
    """

    private var profile: Profile := Profile.`None`
    private val isOutlinePickle: Boolean = attributes.isOutline
    private val isJavaPickle: Boolean = attributes.isJava

    open def treeAnnots(tree: untpd.MemberDef): List[Tree] =
        ts = annotTrees.lookup(tree)
        if ts == None: Nil else: ts.toList

    open def typeAnnots: List[Tree] = annotatedTypeTrees.toList
    open def docString(tree: untpd.MemberDef): Option[Comment] = Option(docStrings.lookup(tree))

    private inline def withLength(inline op: Unit) =
        lengthAddr = reserveRef(relative = True)
        op
        fillRef(lengthAddr, currentAddr, relative = True)

    private inline def passesConditionForErroringBestEffortCode(condition: => Boolean)(using Context): Boolean =
        """ There are certain expectations with code which is naturally able to reach
            pickling phase as opposed to one that uses best-effort compilation features.
            When pickling betasty files, we do some custom checks, in case those
            expectations cannot be fulfilled, and if so, then we can try to do something
            else (usually pickle an ERRORtype).
            For regular non best-effort compilation (without -Ybest-effort with thrown errors
            and without using .betasty on classpath), this will always return true.
        """
        not ((ctx.isBestEffort and ctx.reporter.errorsReported) or ctx.usedBestEffortTasty) or condition

    open def addrOfSym(sym: Symbol): Option[Addr] = symRefs.get(sym)

    open def preRegister(tree: Tree)(using Context): Unit =
        match tree:
        case (tree: MemberDef): symRefs.getOrElseUpdate(tree.symbol, NoAddr)
        case _: ()

    open def registerDef(sym: Symbol): Unit =
        symRefs(sym) := currentAddr
        refs = forwardSymRefs.lookup(sym)
        if refs != None:
            refs.foreach(fillRef(_, currentAddr, relative = False))
            forwardSymRefs -= sym

    open def pickleName(name: Name): Unit = writeNat(nameIndex(name).index)

    private def pickleNameAndSig(name: Name, sig: Signature, target: Name): Unit =
        pickleName:
            if (sig `eq` Signature.NotAMethod): name else: SignedName(name.toTermName, sig, target.asTermName)

    private def pickleSymRef(sym: Symbol)(using Context) =
        val label: Addr | Null = symRefs.lookup(sym)
        if label == None:
            # See pos/t1957.scala for an example where this can happen.
            # I believe it's a bug in typer: the type of an implicit argument refers
            # to a closure parameter outside the closure itself. TODO: track this down, so that we
            # can eliminate this case.
            report.log(i"pickling reference to as yet undefined {sym} in {sym.owner}", sym.srcPos)
            pickleForwardSymRef(sym)
        else if label == NoAddr: pickleForwardSymRef(sym)
        else: writeRef(label)

    private def pickleForwardSymRef(sym: Symbol)(using Context) =
        ref = reserveRef(relative = False)
        assert(not sym.`is`(Flags.Package), sym)
        forwardSymRefs(sym) := ref :: forwardSymRefs.getOrElse(sym, Nil)

    private def isLocallyDefined(sym: Symbol)(using Context) =
        sym.topLevelClass.isLinkedWith(pickler.rootCls)

    open def pickleConstant(c: Constant)(using Context): Unit =
        match c.tag:
        case UnitTag: writeByte(UNITconst)
        case BooleanTag: writeByte(if (c.booleanValue): TRUEconst else: FALSEconst)
        case ByteTag:
            writeByte(BYTEconst)
            writeInt(c.byteValue)
        case ShortTag:
            writeByte(SHORTconst)
            writeInt(c.shortValue)
        case CharTag:
            writeByte(CHARconst)
            writeNat(c.charValue)
        case IntTag:
            writeByte(INTconst)
            writeInt(c.intValue)
        case LongTag:
            writeByte(LONGconst)
            writeLongInt(c.longValue)
        case FloatTag:
            writeByte(FLOATconst)
            writeInt(java.lang.Float.floatToRawIntBits(c.floatValue))
        case DoubleTag:
            writeByte(DOUBLEconst)
            writeLongInt(java.lang.Double.doubleToRawLongBits(c.doubleValue))
        case StringTag:
            writeByte(STRINGconst)
            pickleName(c.stringValue.toTermName)
        case NullTag: writeByte(NULLconst)
        case ClazzTag:
            writeByte(CLASSconst)
            pickleType(c.typeValue)

    open def pickleVariances(tp: Type)(using Context): Unit =
        match tp:
        case (tp: HKTypeLambda) if tp.isDeclaredVarianceLambda:
            for v in tp.declaredVariances:
                writeByte:
                    if v.`is`(Covariant): COVARIANT
                    else if v.`is`(Contravariant): CONTRAVARIANT
                    else: STABLE
        case _: ()

    open def pickleType(tpe0: Type, richTypes: Boolean = False)(using Context): Unit =
        tpe = tpe0.stripTypeVar
        printOnAssertionError(i"error when pickling type {tpe}"):
            val prev: Addr | Null = pickledTypes.lookup(tpe)
            if (prev == None):
                pickledTypes(tpe) := currentAddr
                pickleNewType(tpe, richTypes)
            else:
                writeByte(SHAREDtype)
                writeRef(prev)

    private def pickleNewType(tpe: Type, richTypes: Boolean)(using Context): Unit =
        match tpe:
        case FlexibleType(hi):
            writeByte(FLEXIBLEtype)
            withLength(pickleType(hi, richTypes))
        case AppliedType(tycon, args):
            if tycon.typeSymbol == defn.MatchCaseClass:
                writeByte(MATCHCASEtype)
                withLength(args.foreach(pickleType(_)))
            else:
                writeByte(APPLIEDtype)
                withLength:
                    pickleType(tycon)
                    args.foreach(pickleType(_))
        case ConstantType(value): pickleConstant(value)
        case (tpe: NamedType):
            sym = tpe.symbol

            def pickleExternalRef(sym: Symbol) =
                isShadowedRef = sym.isClass and tpe.prefix.member(sym.name).symbol != sym
                if sym.`is`(Flags.Private) or isShadowedRef:
                    writeByte(if (tpe.isType): TYPEREFin else: TERMREFin)
                    withLength:
                        pickleNameAndSig(sym.name, sym.signature, sym.targetName)
                        pickleType(tpe.prefix)
                        pickleType(sym.owner.typeRef)
                else if isJavaPickle and sym == defn.FromJavaObjectSymbol: pickleType(defn.ObjectType)
                else:
                    # when unpickling Java TASTy, replace by <FromJavaObject>

                    writeByte(if (tpe.isType): TYPEREF else: TERMREF)
                    pickleNameAndSig(sym.name, tpe.signature, sym.targetName)
                    pickleType(tpe.prefix)

            if (sym.`is`(Flags.Package)):
                writeByte(if (tpe.isType): TYPEREFpkg else: TERMREFpkg)
                pickleName(sym.fullName)
            else if (tpe.prefix == NoPrefix):
                writeByte(if (tpe.isType): TYPEREFdirect else: TERMREFdirect)
                if Config.checkLevelsOnConstraints and not symRefs.contains(sym) and not sym.isPatternBound and not sym.hasAnnotation(defn.QuotedRuntimePatterns_patternTypeAnnot):
                    report.error(em"pickling reference to as yet undefined {tpe} with symbol {sym}", sym.srcPos)
                pickleSymRef(sym)
            else:
                match tpe.designator:
                case (name: Name):
                    writeByte(if (tpe.isType): TYPEREF else: TERMREF)
                    pickleName(name); pickleType(tpe.prefix)
                case (sym: Symbol):
                    if (isLocallyDefined(sym)):
                        writeByte(if (tpe.isType): TYPEREFsymbol else: TERMREFsymbol)
                        pickleSymRef(sym); pickleType(tpe.prefix)
                    else: pickleExternalRef(sym)
        case (tpe: ThisType):
            if (tpe.cls.`is`(Flags.Package) and not tpe.cls.isEffectiveRoot):
                writeByte(TERMREFpkg)
                pickleName(tpe.cls.fullName)
            else:
                writeByte(THIS)
                pickleType(tpe.tref)
        case (tpe: SuperType):
            writeByte(SUPERtype)
            withLength:
                pickleType(tpe.thistpe)
                pickleType(tpe.supertpe)
        case (tpe: RecThis):
            writeByte(RECthis)
            val binderAddr: Addr | Null = pickledTypes.lookup(tpe.binder)
            assert(binderAddr != None, tpe.binder)
            writeRef(binderAddr)
        case (tpe: SkolemType): pickleType(tpe.info)
        case (tpe: RefinedType):
            writeByte(REFINEDtype)
            withLength:
                pickleName(tpe.refinedName)
                pickleType(tpe.parent)
                pickleType(tpe.refinedInfo, richTypes = True)
        case (tpe: RecType):
            writeByte(RECtype)
            pickleType(tpe.parent)
        case (tpe: TypeBounds):
            writeByte(TYPEBOUNDS)
            withLength:
                pickleType(tpe.lo, richTypes)
                if not tpe.isInstanceOf[AliasingBounds]: pickleType(tpe.hi, richTypes)
                pickleVariances(tpe.hi)
        case (tpe: AnnotatedType):
            writeByte(ANNOTATEDtype)
            withLength:
                pickleType(tpe.parent, richTypes)
                match tpe.annot:
                case (ann: CompactAnnotation):
                    if sourceVersion.enablesCompactAnnotation: pickleType(ann.tpe)
                    else:
                        atree = ann.oldTree
                        pickleTree(atree)
                        annotatedTypeTrees += atree
                case ann:
                    pickleTree(ann.tree)
                    annotatedTypeTrees += ann.tree
        case (tpe: AndType):
            writeByte(ANDtype)
            withLength:
                pickleType(tpe.tp1, richTypes)
                pickleType(tpe.tp2, richTypes)
        case (tpe: OrType):
            writeByte(ORtype)
            withLength:
                pickleType(tpe.tp1, richTypes)
                pickleType(tpe.tp2, richTypes)
        case (tpe: ExprType):
            writeByte(BYNAMEtype)
            pickleType(tpe.underlying)
        case (tpe: HKTypeLambda): pickleMethodic(TYPELAMBDAtype, tpe, EmptyFlags)
        case (tpe: MatchType):
            writeByte(MATCHtype)
            withLength:
                pickleType(tpe.bound)
                pickleType(tpe.scrutinee)
                tpe.cases.foreach(pickleType(_))
        case (tpe: PolyType) if richTypes: pickleMethodic(POLYtype, tpe, EmptyFlags)
        case (tpe: MethodType) if richTypes:
            var mods := EmptyFlags
            if tpe.isContextualMethod: mods |= Given
            else if tpe.isImplicitMethod: mods |= Implicit
            pickleMethodic(METHODtype, tpe, mods)
        case (tpe: ParamRef):
            pickled = pickleParamRef(tpe)
            if not ctx.isBestEffort: assert(pickled, s"orphan parameter reference: {tpe}")
            else if not pickled: pickleErrorType()
        case (tpe: LazyRef): pickleType(tpe.ref)
        case _ if ctx.isBestEffort: pickleErrorType()

    open def pickleMethodic(tag: Int, tpe: LambdaType, mods: FlagSet)(using Context): Unit =
        writeByte(tag)
        withLength:
            pickleType(tpe.resultType, richTypes = True)
            tpe.paramNames.lazyZip(tpe.paramInfos).foreach: (name, tpe) =>
                pickleType(tpe)
                pickleName(name)
            if (mods != EmptyFlags): pickleFlags(mods, tpe.isTermLambda)

    open def pickleParamRef(tpe: ParamRef)(using Context): Boolean =
        val binder: Addr | Null = pickledTypes.lookup(tpe.binder)
        if (binder != None):
            writeByte(PARAMtype)
            withLength:
                writeRef(binder)
                writeNat(tpe.paramNum)
            True
        else: False

    open def pickleErrorType(): Unit = writeByte(ERRORtype)

    open def pickleTpt(tpt: Tree)(using Context): Unit =
        if passesConditionForErroringBestEffortCode(tpt.isType): pickleTree(tpt) else: pickleErrorType()

    open def pickleTreeUnlessEmpty(tree: Tree)(using Context): Unit =
        if (not tree.isEmpty): pickleTree(tree)

    open def pickleElidedUnlessEmpty(tree: Tree, tp: Type)(using Context): Unit =
        if not tree.isEmpty:
            writeByte(ELIDED)
            pickleType(tp)

    open def pickleDef(tag: Int, mdef: MemberDef, tpt: Tree, rhs: Tree = EmptyTree, pickleParams: => Unit = ())(using Context): Unit =
        sym = mdef.symbol

        def isDefSymPreRegisteredAndTreeHasCorrectStructure() =
            symRefs.get(sym) == Some(NoAddr)
            and #[ check if symbol id preregistered (with the preRegister method) ]# not (tag == TYPEDEF and tpt.isInstanceOf[Template] and not tpt.symbol.exists)
        # in case this is a TEMPLATE, check if we are able to pickle it

        if passesConditionForErroringBestEffortCode(isDefSymPreRegisteredAndTreeHasCorrectStructure()):
            assert(symRefs(sym) == NoAddr, sym)
            registerDef(sym)
            writeByte(tag)
            addr = currentAddr
            ctx.handleRecursive("tree pickling", mdef, mdef):
                withLength:
                    pickleName(sym.name)
                    pickleParams
                    match tpt:
                    case (_: Template) | (_: Hole): pickleTree(tpt)
                    case _ if tpt.isType: pickleTpt(tpt)
                    case _ if ctx.isBestEffort: pickleErrorType()
                    if isOutlinePickle and sym.isTerm and isJavaPickle:
                        # TODO: if we introduce outline typing for Scala definitions
                        # then we will need to update the check here
                        pickleElidedUnlessEmpty(rhs, tpt.tpe)
                    else: pickleTreeUnlessEmpty(rhs)
                    pickleModifiers(sym, mdef)
            if sym.`is`(Method) and sym.owner.isClass:
                profile.recordMethodSize(sym, (currentAddr.index - addr.index) `max` 1, mdef.span)
            for docCtx in ctx.docCtx:
                comment = docCtx.docstrings.lookup(sym)
                if comment != None: docStrings(mdef) := comment

    open def pickleParam(tree: Tree)(using Context): Unit =
        registerTreeAddr(tree)
        match tree:
        case (tree: ValDef): pickleDef(PARAM, tree, tree.tpt)
        case (tree: TypeDef): pickleDef(TYPEPARAM, tree, tree.rhs)

    open def pickleParams(trees: List[Tree])(using Context): Unit =
        trees.foreach(preRegister)
        trees.foreach(pickleParam)

    open def pickleStats(stats: List[Tree])(using Context): Unit =
        stats.foreach(preRegister)
        stats.foreach(stat => if (not stat.isEmpty): pickleTree(stat))

    open def pickleTree(tree: Tree)(using Context): Unit =
        addr = registerTreeAddr(tree)
        if (addr != currentAddr):
            writeByte(SHAREDterm)
            writeRef(addr)
        else:
            try:
                match tree:
                case Ident(name):
                    if passesConditionForErroringBestEffortCode(tree.hasType):
                        match tree.tpe:
                        case (tp: TermRef) if name != nme.WILDCARD:
                            # wildcards are pattern bound, need to be preserved as ids.
                            pickleType(tp)
                        case tp:
                            writeByte(if (tree.isType): IDENTtpt else: IDENT)
                            pickleName(name)
                            pickleType(tp)
                    else: pickleErrorType()
                case This(qual):
                    # This may be needed when pickling a `This` inside a capture set. See #19662 and #19859.
                    # In this case, we pickle the tree as null.asInstanceOf[tree.tpe].
                    # Since the pickled tree is not the same as the input, special handling is needed
                    # in the tree printer when testing the pickler. See [[PlainPrinter#homogenize]].
                    inline def pickleCapturedThis =
                        pickleTree(Literal(Constant(None)).cast(tree.tpe).withSpan(tree.span))

                    if (qual.isEmpty): if tree.tpe.isSingleton: pickleType(tree.tpe) else: pickleCapturedThis
                    else:
                        match tree.tpe:
                        case ThisType(tref):
                            writeByte(QUALTHIS)
                            pickleTree(qual.withType(tref))
                        case (_: ErrorType) if ctx.isBestEffort:  # it has a type, so it's a valid tpd.Tree
                            if qual.hasType: pickleTree(qual.asInstanceOf[Tree]) else: pickleErrorType()
                        case _: pickleCapturedThis
                case Select(qual, name):
                    match name:
                    case OuterSelectName(_, levels):
                        writeByte(SELECTouter)
                        withLength:
                            writeNat(levels)
                            pickleTree(qual)
                            val SkolemType(tp) = (tree.tpe: @unchecked)
                            pickleType(tp)
                    case _:
                        sym = tree.symbol
                        ename = sym.targetName
                        if passesConditionForErroringBestEffortCode(tree.hasType):
                            # #19951 The signature of a constructor of a Java annotation is irrelevant
                            sig =
                                if name == nme.CONSTRUCTOR and sym.exists and sym.owner.`is`(JavaAnnotation): Signature.NotAMethod
                                else: tree.tpe.signature

                            selectFromQualifier =  # holes have no symbol  # no overload resolution necessary  # polymorphic function type
                                name.isTypeName or qual.isInstanceOf[Hole] or sig == Signature.NotAMethod or not sym.exists
                                or tree.denot.asSingleDenotation.isRefinedMethod
                            # refined methods have no defining class symbol

                            if selectFromQualifier:
                                writeByte(if name.isTypeName: SELECTtpt else: SELECT)
                                pickleNameAndSig(name, sig, ename)
                                pickleTree(qual)
                            else:
                                # select from owner
                                writeByte(SELECTin)
                                withLength:
                                    pickleNameAndSig(name, sym.signature, ename)
                                    pickleTree(qual)
                                    pickleType(sym.owner.typeRef)
                        else:
                            writeByte(if name.isTypeName: SELECTtpt else: SELECT)
                            pickleNameAndSig(name, Signature.NotAMethod, ename)
                            pickleTree(qual)
                case Apply(fun, args):
                    funSym = fun.symbol
                    if (funSym `eq` defn.throwMethod):
                        writeByte(THROW)
                        pickleTree(args.head)
                    else if funSym.originalSignaturePolymorphic.exists:
                        writeByte(APPLYsigpoly)
                        withLength:
                            pickleTree(fun)
                            pickleType(fun.tpe.widenTermRefExpr, richTypes = True)  # this widens to a MethodType, so need richTypes
                            args.foreach(pickleTree)
                    else:
                        writeByte(APPLY)
                        withLength:
                            pickleTree(fun)
                            # #19951 Do not pickle default arguments to Java annotation constructors
                            if funSym.isClassConstructor and funSym.owner.`is`(JavaAnnotation):
                                for arg in args:
                                    match arg:
                                    case NamedArg(_, Ident(nme.WILDCARD)): ()
                                    case _: pickleTree(arg)
                            else: args.foreach(pickleTree)
                case TypeApply(fun, args):
                    writeByte(TYPEAPPLY)
                    withLength:
                        pickleTree(fun)
                        args.foreach(pickleTpt)
                case Literal(const1):
                    if passesConditionForErroringBestEffortCode(tree.hasType):
                        pickleConstant:
                            match tree.tpe:
                            case ConstantType(const2): const2
                            case _: const1
                    else: pickleConstant(const1)
                case Super(qual, mix):
                    writeByte(SUPER)
                    withLength:
                        pickleTree(qual)
                        if (not mix.isEmpty):
                            # mixinType being a TypeRef when mix is non-empty is enforced by TreeChecker#checkSuper
                            val SuperType(_, mixinType: TypeRef) = (tree.tpe: @unchecked)
                            pickleTree(mix.withType(mixinType))
                case New(tpt):
                    writeByte(NEW)
                    pickleTpt(tpt)
                case Typed(expr, tpt):
                    writeByte(TYPED)
                    withLength:
                        pickleTree(expr)
                        pickleTpt(tpt)
                case NamedArg(name, arg):
                    writeByte(NAMEDARG)
                    pickleName(name)
                    pickleTree(arg)
                case Assign(lhs, rhs):
                    writeByte(ASSIGN)
                    withLength:
                        pickleTree(lhs)
                        pickleTree(rhs)
                case Block(stats, expr):
                    writeByte(BLOCK)
                    stats.foreach(preRegister)
                    withLength:
                        pickleTree(expr)
                        stats.foreach(pickleTree)
                case If(cond, thenp, elsep) as tree:
                    writeByte(IF)
                    withLength:
                        if (tree.isInline): writeByte(INLINE)
                        pickleTree(cond)
                        pickleTree(thenp)
                        pickleTree(elsep)
                case Closure(env, meth, tpt):
                    writeByte(LAMBDA)
                    assert(env.isEmpty)
                    withLength:
                        pickleTree(meth)
                        if (tpt.tpe.exists): pickleTpt(tpt)
                case Match(selector, cases) as tree:
                    writeByte(MATCH)
                    withLength:
                        if (tree.isInline):
                            if (selector.isEmpty): writeByte(IMPLICIT)
                            else:
                                writeByte(INLINE)
                                pickleTree(selector)
                        else if tree.isSubMatch:
                            writeByte(SUBMATCH)
                            pickleTree(selector)
                        else: pickleTree(selector)
                        tree.cases.foreach(pickleTree)
                case CaseDef(pat, guard, rhs):
                    writeByte(CASEDEF)
                    withLength:
                        pickleTree(pat)
                        pickleTree(rhs)
                        pickleTreeUnlessEmpty(guard)
                case Return(expr, _ as `from`):
                    writeByte(RETURN)
                    withLength:
                        pickleSymRef(`from`.symbol)
                        pickleTreeUnlessEmpty(expr)
                case WhileDo(cond, body):
                    writeByte(WHILE)
                    withLength:
                        pickleTree(cond)
                        pickleTree(body)
                case Try(block, cases, finalizer):
                    writeByte(TRY)
                    withLength:
                        pickleTree(block)
                        cases.foreach(pickleTree)
                        pickleTreeUnlessEmpty(finalizer)
                case SeqLiteral(elems, elemtpt):
                    writeByte(REPEATED)
                    withLength:
                        pickleTree(elemtpt)
                        elems.foreach(pickleTree)
                case Inlined(call, bindings, expansion) as tree:
                    writeByte(INLINED)
                    bindings.foreach(preRegister)
                    withLength:
                        pickleTree(expansion)
                        if (not tree.inlinedFromOuterScope): pickleTree(call)
                        bindings.foreach: b =>
                            assert(b.isInstanceOf[DefDef] or b.isInstanceOf[ValDef])
                            pickleTree(b)
                case Bind(name, body):
                    sym = tree.symbol
                    registerDef(sym)
                    writeByte(BIND)
                    withLength:
                        pickleName(name)
                        pickleType(sym.info)
                        pickleTree(body)
                        pickleFlags(sym.flags &~ Case, sym.isTerm)
                case Alternative(alts):
                    writeByte(ALTERNATIVE)
                    withLength(alts.foreach(pickleTree))
                case UnApply(fun, implicits, patterns):
                    writeByte(UNAPPLY)
                    withLength:
                        pickleTree(fun)
                        for implicitArg in implicits:
                            writeByte(IMPLICITarg)
                            pickleTree(implicitArg)
                        pickleType(tree.tpe)
                        patterns.foreach(pickleTree)
                case (tree: ValDef): pickleDef(VALDEF, tree, tree.tpt, tree.rhs)
                case (tree: DefDef):
                    def pickleParamss(paramss: List[ParamClause]): Unit =
                        match paramss:
                        case Nil: ()
                        case Nil :: rest:
                            writeByte(EMPTYCLAUSE)
                            pickleParamss(rest)
                        case ((param1 :: _) as params) :: rest:
                            pickleParams(params)
                            match rest:
                            case (param2 :: _) :: _ if param1.isInstanceOf[untpd.TypeDef] == param2.isInstanceOf[untpd.TypeDef]:
                                writeByte(SPLITCLAUSE)
                            case _: ()
                            pickleParamss(rest)

                    pickleDef(DEFDEF, tree, tree.tpt, tree.rhs, pickleParamss(tree.paramss))
                case (tree: TypeDef): pickleDef(TYPEDEF, tree, tree.rhs)
                case (tree: Template):
                    registerDef(tree.symbol)
                    writeByte(TEMPLATE)
                    val (params, rest) = decomposeTemplateBody(tree.body)
                    withLength:
                        pickleParams(params)
                        tree.parents.foreach(pickleTree)
                        val ClassInfo(_, _, _, _, selfInfo) as cinfo = (tree.symbol.owner.info: @unchecked)
                        if (not tree._self_.isEmpty):
                            writeByte(SELFDEF)
                            pickleName(tree._self_.name)
                            if (not tree._self_.tpt.isEmpty): pickleTree(tree._self_.tpt)
                            else:
                                if (not tree._self_.isEmpty): registerTreeAddr(tree._self_)
                                pickleType:
                                    match selfInfo:
                                    case (sym: Symbol): sym.info
                                    case (tp: Type): tp
                        if isJavaPickle:
                            rest0 =
                                rest.dropWhile:
                                    case (stat: ValOrDefDef): stat.symbol.`is`(Flags.Invisible)
                                    case _: False

                            if tree.constr.symbol.`is`(Flags.Invisible):
                                writeByte(SPLITCLAUSE)
                                pickleStats(rest0)
                            else: pickleStats(tree.constr :: rest0)
                        else: pickleStats(tree.constr :: rest)
                case Import(expr, selectors):
                    writeByte(IMPORT)
                    withLength:
                        pickleTree(expr)
                        pickleSelectors(selectors)
                case Export(expr, selectors):
                    writeByte(EXPORT)
                    withLength:
                        pickleTree(expr)
                        pickleSelectors(selectors)
                case PackageDef(pid, stats):
                    writeByte(PACKAGE)
                    withLength:
                        pickleType(pid.tpe)
                        pickleStats(stats)
                case (tree: TypeTree):
                    if passesConditionForErroringBestEffortCode(tree.hasType): pickleType(tree.tpe)
                    else: pickleErrorType()
                case SingletonTypeTree(ref):
                    tp = ref.tpe
                    tp1 = tp.deskolemized
                    if tp1 `ne` tp: pickleType(tp1)
                    else:
                        writeByte(SINGLETONtpt)
                        pickleTree(ref)
                case RefinedTypeTree(parent, refinements):
                    if (refinements.isEmpty): pickleTree(parent)
                    else if passesConditionForErroringBestEffortCode(refinements.head.symbol.exists):
                        refineCls = refinements.head.symbol.owner.asClass
                        registerDef(refineCls)
                        pickledTypes(refineCls.typeRef) := currentAddr
                        writeByte(REFINEDtpt)
                        refinements.foreach(preRegister)
                        withLength:
                            pickleTree(parent)
                            refinements.foreach(pickleTree)
                    else: pickleErrorType()
                case AppliedTypeTree(tycon, args):
                    writeByte(APPLIEDtpt)
                    withLength:
                        pickleTree(tycon)
                        args.foreach(pickleTree)
                case MatchTypeTree(bound, selector, cases):
                    writeByte(MATCHtpt)
                    withLength:
                        if (not bound.isEmpty): pickleTree(bound)
                        pickleTree(selector)
                        cases.foreach(pickleTree)
                case ByNameTypeTree(tp):
                    writeByte(BYNAMEtpt)
                    pickleTree(tp)
                case Annotated(tree, annot):
                    writeByte(ANNOTATEDtpt)
                    withLength:
                        pickleTree(tree)
                        pickleTree(annot)
                case LambdaTypeTree(tparams, body):
                    writeByte(LAMBDAtpt)
                    withLength:
                        pickleParams(tparams)
                        pickleTree(body)
                case TypeBoundsTree(lo, hi, alias):
                    writeByte(TYPEBOUNDStpt)
                    withLength:
                        pickleTree(lo)
                        if alias.isEmpty:
                            if hi `ne` lo: pickleTree(hi)
                        else:
                            pickleTree(hi)
                            pickleTree(alias)
                case Quote(body, Nil) as tree:
                    assert(
                        body.isTerm,
                        "Quote with type should not be pickled.\n              |Quote with type should only exists after staging phase at staging level 0.".stripMargin
                    )
                    writeByte(QUOTE)
                    withLength:
                        pickleTree(body)
                        pickleType(tree.bodyType)
                case Splice(expr):
                    writeByte(SPLICE)
                    withLength:
                        pickleTree(expr)
                        pickleType(tree.tpe)
                case QuotePattern(bindings, body, quotes):
                    writeByte(QUOTEPATTERN)
                    withLength:
                        if body.isType: writeByte(EXPLICITtpt)
                        pickleTree(body)
                        pickleTree(quotes)
                        pickleType(tree.tpe)
                        bindings.foreach(pickleTree)
                case SplicePattern(pat, targs, args):
                    writeByte(SPLICEPATTERN)
                    withLength:
                        pickleTree(pat)
                        pickleType(tree.tpe)
                        for targ in targs:
                            writeByte(EXPLICITtpt)
                            pickleTree(targ)
                        args.foreach(pickleTree)
                case Hole(_, idx, args, _):
                    writeByte(HOLE)
                    withLength:
                        writeNat(idx)
                        pickleType(tree.tpe, richTypes = True)
                        args.foreach: arg =>
                            match arg.tpe:
                            case (_: TermRef) if arg.isType: writeByte(EXPLICITtpt)
                            case _: ()
                            pickleTree(arg)
                case other if ctx.isBestEffort: pickleErrorType()
            except Throwable as _ex_ :
                match _ex_ :
                case (ex: TypeError):
                    report.error(ex.toMessage, tree.srcPos.focus)
                    pickleErrorType()
                case NonFatal(t):
                    println(i"error when pickling tree {tree} of class {tree.getClass}")
                    raise t
                case _: raise

    open def pickleSelectors(selectors: List[untpd.ImportSelector])(using Context): Unit =
        for sel in selectors:
            pickleSelector(IMPORTED, sel.imported)
            match sel.renamed:
            case Ident(_) as to: pickleSelector(RENAMED, to)
            case _: ()
            match sel.bound:
            case untpd.TypedSplice(tpt) as bound:
                registerTreeAddr(bound)
                writeByte(BOUNDED)
                pickleTree(tpt)
            case _: ()

    open def pickleSelector(tag: Int, id: untpd.Ident)(using Context): Unit =
        registerTreeAddr(id)
        writeByte(tag)
        pickleName(id.name)

    open def pickleModifiers(sym: Symbol, mdef: MemberDef)(using Context): Unit =
        from .Flags import *
        var flags := sym.flags
        privateWithin = sym.privateWithin
        if (privateWithin.exists):
            writeByte(if (flags.`is`(Protected)): PROTECTEDqualified else: PRIVATEqualified)
            pickleType(privateWithin.typeRef)
            flags := flags &~ Protected
        if (flags.`is`(ParamAccessor) and sym.isTerm and not sym.isSetter): flags := flags &~ ParamAccessor  # we only generate a tag for parameter setters
        pickleFlags(flags, sym.isTerm)
        annots = sym.annotations.foreach(pickleAnnotation(sym, mdef, _))

    open def pickleFlags(flags: FlagSet, isTerm: Boolean)(using Context): Unit =
        from .Flags import *

        def writeModTag(tag: Int) =
            assert(isModifierTag(tag))
            writeByte(tag)

        if flags.`is`(Scala2x): assert(attributes.scala2StandardLibrary)
        if flags.`is`(Private): writeModTag(PRIVATE)
        if flags.`is`(Protected): writeModTag(PROTECTED)
        if flags.`is`(Final, butNot = Module): writeModTag(FINAL)
        if flags.`is`(Case): writeModTag(CASE)
        if flags.`is`(Override): writeModTag(OVERRIDE)
        if flags.`is`(Inline): writeModTag(INLINE)
        if flags.`is`(InlineProxy): writeModTag(INLINEPROXY)
        if flags.`is`(Macro): writeModTag(MACRO)
        if flags.`is`(JavaStatic): writeModTag(STATIC)
        if flags.`is`(Module): writeModTag(OBJECT)
        if flags.`is`(Enum): writeModTag(ENUM)
        if flags.`is`(Local): writeModTag(LOCAL)
        if flags.`is`(Synthetic): writeModTag(SYNTHETIC)
        if flags.`is`(Artifact): writeModTag(ARTIFACT)
        if flags.`is`(Transparent): writeModTag(TRANSPARENT)
        if flags.`is`(Infix): writeModTag(INFIX)
        if flags.`is`(Invisible): writeModTag(INVISIBLE)
        if flags.`is`(Erased): writeModTag(ERASED)
        if flags.`is`(Exported): writeModTag(EXPORTED)
        if flags.`is`(Given): writeModTag(GIVEN)
        if flags.`is`(Implicit): writeModTag(IMPLICIT)
        if flags.`is`(Tracked): writeModTag(TRACKED)
        if flags.`is`(Open): writeModTag(OPEN)
        if isTerm:
            if flags.`is`(Lazy, butNot = Module): writeModTag(LAZY)
            if flags.`is`(AbsOverride):
                writeModTag(ABSTRACT)
                writeModTag(OVERRIDE)
            if flags.`is`(Mutable): writeModTag(MUTABLE)
            if flags.`is`(Accessor): writeModTag(FIELDaccessor)
            if flags.`is`(CaseAccessor): writeModTag(CASEaccessor)
            if flags.`is`(HasDefault): writeModTag(HASDEFAULT)
            if flags.isAllOf(StableMethod): writeModTag(STABLE)  # other StableRealizable flag occurrences are either implied or can be recomputed
            if flags.`is`(Extension): writeModTag(EXTENSION)
            if flags.`is`(ParamAccessor): writeModTag(PARAMsetter)
            if flags.`is`(SuperParamAlias): writeModTag(PARAMalias)
            assert(not flags.`is`(Label))
        else:
            if flags.`is`(Sealed): writeModTag(SEALED)
            if flags.`is`(Abstract): writeModTag(ABSTRACT)
            if flags.`is`(Trait): writeModTag(TRAIT)
            if flags.`is`(Covariant): writeModTag(COVARIANT)
            if flags.`is`(Contravariant): writeModTag(CONTRAVARIANT)
            if flags.`is`(Opaque): writeModTag(OPAQUE)
            if flags.`is`(Into): writeModTag(INTO)
    end pickleFlags

    private def isUnpicklable(owner: Symbol, ann: Annotation)(using Context) =
        match ann:
        case Annotation.Child(sym): sym.isInaccessibleChildOf(owner)
        # If child annotation refers to a local class or enum value under
        # a different toplevel class, it is impossible to pickle a reference to it.
        # Such annotations will be reconstituted when unpickling the child class.
        # See tests/pickling/i3149.scala
        case _ if ctx.isBestEffort and not ann.symbol.denot.isError: True
        case _: defn.unpicklableAnnotations.contains(ann.symbol)

    open def pickleAnnotation(owner: Symbol, mdef: MemberDef, ann: Annotation)(using Context): Unit =
        if not isUnpicklable(owner, ann):
            writeByte(ANNOTATION)

            annotTree =
                match ann:
                case (ann: CompactAnnotation): if sourceVersion.enablesCompactAnnotation: ann.tree else: ann.oldTree
                case _: ann.tree

            withLength:
                pickleType(ann.symbol.typeRef)
                pickleTree(annotTree)
            var treeBuf := annotTrees.lookup(mdef)
            if treeBuf == None:
                treeBuf := new mutable.ListBuffer[Tree]
                annotTrees(mdef) := treeBuf
            treeBuf += annotTree

    # ---- main entry points ---------------------------------------

    open def pickle(trees: List[Tree])(using Context): Unit =
        profile := Profile.current
        for tree in trees: if not tree.isEmpty: pickleTree(tree)

        def missing =
            forwardSymRefs.keysIterator.map(sym => i"{sym.showLocated} (line {sym.srcPos.line}) #{sym.id}").toList

        assert(forwardSymRefs.isEmpty, i"unresolved symbols: {missing}%, % when pickling {ctx.source}")

    open def compactify(scratch: ScratchData = new ScratchData): Unit =
        buf.compactify(scratch)

        def updateMapWithDeltas(mp: MutableSymbolMap[Addr]) =
            keys = new Array[Symbol](mp.size)
            it = mp.keysIterator
            var i := 0
            while i < keys.length:
                keys(i) := it.next()
                i += 1
            assert(not it.hasNext)
            i := 0
            while i < keys.length:
                key = keys(i)
                mp(key) := adjusted(mp(key), scratch)
                i += 1

        updateMapWithDeltas(symRefs)
