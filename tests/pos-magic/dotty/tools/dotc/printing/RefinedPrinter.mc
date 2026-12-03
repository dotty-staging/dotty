# package dotty.tools
# package dotc
# package printing
from .core import *
from .core.TypeErrors import TypeError
from .Constants import *
from .Texts import *
from .Types import *
from .Flags import *
from .Names import *
from .Symbols import *
from .NameOps import *
from .TypeErasure import ErasedValueType
from .Contexts import *
from .Annotations import Annotation
from .Denotations import *
from .SymDenotations import *
from .StdNames import nme, tpnme
from .ast import Trees, tpd, untpd
from .tpd import closureDef
from .typer import Implicits, Namer, Applications
from .typer.ProtoTypes import *
from .Trees import *
from .TypeApplications import *
from .NameKinds import WildcardParamName, DefaultGetterName
from .util.Chars import isOperatorPart
from .config import Config, Feature
from .config.Feature import sourceVersion
from .config.SourceVersion import *
from .dotty.tools.dotc.util import SourcePosition
from .dotty.tools.dotc.ast.untpd import MemberDef, Modifiers, PackageDef, RefTree, Template, TypeDef, ValOrDefDef
from .cc import *
from .cc.CaptureOps import IllegalCaptureRef, captureSet, isRetains, retainedElements, retainedSet
from .cc.Mutability import isUpdateMethod
from .dotty.tools.dotc.parsing import JavaParsers
from .dotty.tools.dotc.transform.TreeExtractors import BinaryOp

open class RefinedPrinter(_ctx: Context) extends PlainPrinter(_ctx):
    private var enclosingDef: untpd.Tree := untpd.EmptyTree
    """ A stack of enclosing DefDef, TypeDef, or ClassDef, or ModuleDefs nodes"""

    private var myCtx: Context := super.printerContext
    private var printPos := ctx.settings.YprintPos.value
    override open def printerContext: Context = myCtx

    open def withEnclosingDef(enclDef: Tree[?])(op: => Text): Text =
        savedCtx = myCtx
        if (enclDef.hasType and enclDef.symbol.exists): myCtx := ctx.withOwner(enclDef.symbol)
        savedDef = enclosingDef
        enclosingDef := enclDef
        try: op
        finally:
            myCtx := savedCtx
            enclosingDef := savedDef

    open def inPattern(op: => Text): Text =
        savedCtx = myCtx
        myCtx := ctx.addMode(Mode.Pattern)
        try: op
        finally: myCtx := savedCtx

    inline def inContextBracket(inline op: Text): Text =
        savedCtx = myCtx
        try: op
        finally: myCtx := savedCtx

    open def withoutPos(op: => Text): Text =
        savedPrintPos = printPos
        printPos := False
        try: op
        finally: printPos := savedPrintPos

    #[protected]# open def enclDefIsClass: Boolean =
        match enclosingDef:
        case (owner: TypeDef): owner.isClassDef
        case (owner: untpd.ModuleDef): True
        case _: False

    #[protected]# open def PrintableFlags(isType: Boolean): FlagSet =
        fs =  # DOTTY problem: cannot merge these two statements
            if (isType): TypeSourceModifierFlags | Module | Local else: TermSourceModifierFlags | Module | Local

        fs.toCommonFlags

    override open def nameString(name: Name): String =
        def strippedName = if printDebug: name else: name.stripModuleClassSuffix
        if ctx.settings.YdebugNames.value: strippedName.debugString
        else if name.isTypeName and name.`is`(WildcardParamName) and not printDebug: "_"
        else: super.nameString(strippedName)

    override #[protected]# open def simpleNameString(sym: Symbol): String =
        nameString(if (ctx.property(XprintMode).isEmpty): sym.initial.name else: sym.name)

    override open def fullNameString(sym: Symbol): String =
        if not sym.exists or isEmptyPrefix(sym.effectiveOwner) or not homogenizedView and not sym.`is`(Package) and isOmittablePrefix(sym.effectiveOwner):
            nameString(sym)
        else: super.fullNameString(sym)

    override #[protected]# open def fullNameOwner(sym: Symbol): Symbol =
        owner = super.fullNameOwner(sym)
        if (owner.`is`(ModuleClass)): owner.sourceModule else: owner

    override open def toTextRef(tp: SingletonType): Text =
        controlled:
            match tp:
            case (tp: ThisType) if not printDebug:
                cls = tp.cls
                if cls.isAnonymousClass: keywordStr("this")
                else if cls.`is`(ModuleClass):
                    if cls.isStatic: fullNameString(tp.cls.sourceModule)
                    else:
                        match cls.owner.thisType:
                        case (tp: SingletonType): toTextRef(tp) ~ "." ~ nameString(cls)
                        case _: #[ owner is a term, just print the name ]# nameString(cls)
                else: super.toTextRef(tp)
            case (tp: TermRef) if not printDebug:
                if tp.symbol.`is`(Package): fullNameString(tp.symbol) else: super.toTextRef(tp)
            case _: super.toTextRef(tp)

    override open def toTextPrefixOf(tp: NamedType): Text =
        controlled:
            def isOmittable(sym: Symbol) =  # drop <root> and anonymous classes, but not scala, Predef.
                if printDebug: False
                else if homogenizedView: isEmptyPrefix(sym)
                else if sym.isPackageObject: isOmittablePrefix(sym.owner)
                else: isOmittablePrefix(sym)

            def isSkippedPackageObject(sym: Symbol) =
                sym.isPackageObject and not homogenizedView and not printDebug

            match tp.prefix:
            case (thisType: ThisType):
                sym = thisType.cls
                if isSkippedPackageObject(sym): toTextPrefixOf(sym.typeRef)
                else if isOmittable(sym): ""
                else: super.toTextPrefixOf(tp)
            case (termRef: TermRef):
                sym = termRef.symbol
                if isSkippedPackageObject(sym): toTextPrefixOf(termRef)
                else if isOmittable(sym): ""
                else: super.toTextPrefixOf(tp)
            case _: super.toTextPrefixOf(tp)

    override #[protected]# open def toTextParents(parents: List[Type]): Text =
        Text(parents.map(toTextLocal).map(typeText), keywordStr(" with "))

    override #[protected]# open def refinementNameString(tp: RefinedType): String =
        if (tp.parent.isInstanceOf[WildcardType] or tp.refinedName == nme.WILDCARD):
            super.refinementNameString(tp)
        else:
            tsym = tp.parent.member(tp.refinedName).symbol
            if (not tsym.exists): super.refinementNameString(tp) else: simpleNameString(tsym)

    #[protected]# open def arrow(isGiven: Boolean, isPure: Boolean): String =
        (if isGiven: "?" else: "") + (if isPure: "->" else: "=>")

    private def toTextFunction(tp: AppliedType, refs: GeneralCaptureSet | Null): Text =
        val AppliedType(tycon, args) = (tp: @unchecked)
        tsym = tycon.typeSymbol
        toTextFunction(
            args.init,
            args.last,
            tp,
            refs,
            isContextual = tsym.name.isContextFunction,
            isPure = Feature.pureFunsEnabled and not tsym.name.isImpureFunction
        )

    #[protected]# open def funMiddleText(isContextual: Boolean, isPure: Boolean, refs: GeneralCaptureSet | Null): Text =
        val (printPure, refsText) =
            if refs == None: (isPure, Str(""))
            else if isElidableUniversal(refs): (False, Str(""))
            else:
                match refs:
                case (cs: CaptureSet) if cs.isConst and cs.elems.isEmpty: (True, Str(""))
                case _: (isPure, toTextGeneralCaptureSet(refs))
        arrow(isContextual, printPure) ~ refsText

    private def toTextFunction(args: List[Type], res: Type, fn: MethodType | AppliedType, refs: GeneralCaptureSet | Null, isContextual: Boolean, isPure: Boolean): Text =
        changePrec(GlobalPrec):
            val argStr: Text =
                match args:
                case arg :: Nil if not defn.isDirectTupleNType(arg) and not isContextual:
                    atPrec(InfixPrec)(argText(arg))
                case _: "(" ~ argsText(args) ~ ")"

            argStr ~ " " ~ funMiddleText(isContextual, isPure, refs) ~ " " ~ fn.matchWith:
                case (fn: MethodType): CCState.inNewExistentialScope(fn)(argText(res))
                case _: argText(res)

    private def isPrintableFunctionType(tp: RefinedType): Boolean =
        defn.isFunctionType(tp) and not printDebug and tp.refinedInfo.matchWith:
            case (rinfo: MethodOrPoly): not rinfo.resType.isInstanceOf[MethodOrPoly]
            case _: False  # old two parameter section representation of PolyFunctions

    # should be printed as RefiendType now.

    #[protected]# open def toTextMethodAsFunction(info: Type, isPure: Boolean, refs: GeneralCaptureSet | Null): Text =
        def recur(tp: Type, enclInfo: MethodType | Null): Text =
            match tp:
            case (tp: MethodType):
                isContextual = tp.isImplicitMethod
                if cc.CaptureOps.isCaptureCheckingOrSetup and tp.allParamNamesSynthetic and not tp.looksResultDependent and not tp.looksParamDependent and not showUniqueIds and not printDebug and not ccVerbose:
                    # cc.Setup converts all functions to dependent functions. Undo that when printing.
                    toTextFunction(tp.paramInfos, tp.resType, tp, refs, isContextual, isPure)
                else:
                    changePrec(GlobalPrec):
                        "(" ~ paramsText(tp) ~ ") " ~ funMiddleText(isContextual, isPure, refs) ~ " " ~ recur(tp.resultType, tp)
            case (tp: PolyType):
                arrow = if Feature.ccEnabled: "->" else: "=>"
                changePrec(GlobalPrec)("[" ~ paramsText(tp) ~ s"] {arrow} " ~ recur(tp.resultType, enclInfo))
            case _: if enclInfo != None: CCState.inNewExistentialScope(enclInfo)(toText(tp)) else: toText(tp)

        recur(info, None)

    override open def toText(tp: Type): Text =
        controlled:
            def toTextTuple(args: List[Type]): Text = "(" ~ argsText(args) ~ ")"

            def toTextNamedTuple(elems: List[(TermName, Type)]): Text =
                elemsText =
                    atPrec(GlobalPrec)(Text(elems.map((name, tp) => toText(name) ~ " : " ~ argText(tp)), ", "))

                "(" ~ elemsText ~ ")"

            def isInfixType(tp: Type): Boolean =
                match tp:
                case AppliedType(tycon, args):
                    args.length == 2 and:
                        sym = tycon.typeSymbol
                        sym.`is`(Infix) or sym.getAnnotation(defn.ShowAsInfixAnnot).exists(_.argumentConstant(0).forall(_.booleanValue))
                        or not Character.isUnicodeIdentifierStart(tycon.typeSymbol.name.toString.head)
                case _: False

            def tyconName(tp: Type): Name = tp.typeSymbol.name

            def checkAssocMismatch(tp: Type, isRightAssoc: Boolean) =
                match tp:
                case AppliedType(tycon, _): isInfixType(tp) and tyconName(tycon).endsWith(":") != isRightAssoc
                case AndType(_, _): isRightAssoc
                case OrType(_, _): isRightAssoc
                case _: False

            def toTextInfixType(opName: Name, l: Type, r: Type)(op: => Text): Text =
                isRightAssoc = opName.endsWith(":")
                opPrec = parsing.precedence(opName)
                changePrec(opPrec):
                    leftPrec = if (isRightAssoc or checkAssocMismatch(l, isRightAssoc)): opPrec + 1 else: opPrec
                    rightPrec = if (not isRightAssoc or checkAssocMismatch(r, isRightAssoc)): opPrec + 1 else: opPrec
                    atPrec(leftPrec)(argText(l)) ~ " " ~ op ~ " " ~ atPrec(rightPrec)(argText(r))

            def appliedText(tp: Type): Text =
                match tp:
                case AppliedType(tycon, args) as tp:
                    namedElems =
                        try: tp.namedTupleElementTypesUpTo(200, False, normalize = False)
                        except TypeError as ex: Nil

                    if namedElems.nonEmpty: toTextNamedTuple(namedElems)
                    else:
                        match tp.tupleElementTypesUpTo(200, normalize = False):
                        #case Some(types @ (defn.NamedTupleElem(_, _) :: _)) if !printDebug =>
                        #  toTextTuple(types)
                        case Some(types) if types.size >= 2 and not printDebug: toTextTuple(types)
                        case _:
                            tsym = tycon.typeSymbol
                            if tycon.isRepeatedParam: toTextLocal(args.head) ~ "*"
                            else if defn.isFunctionSymbol(tsym): toTextFunction(tp, None)
                            else if isInfixType(tp):
                                val l :: r :: Nil = (args: @unchecked)
                                opName = tyconName(tycon)
                                toTextInfixType(tyconName(tycon), l, r)(simpleNameString(tycon.typeSymbol))
                            else: Str("")
                case _: Str("")

            match homogenize(tp):
            case FlexibleType(_) as tp: super.toText(tp)
            case (tp: AppliedType):
                refined = appliedText(tp)
                if refined.isEmpty: super.toText(tp) else: refined
            # Since RefinedPrinter, unlike PlainPrinter, can output right-associative type-operators, we must override handling
            # of AndType and OrType to account for associativity
            case AndType(tp1, tp2): toTextInfixType(tpnme.raw.AMP, tp1, tp2)(toText(tpnme.raw.AMP))
            case OrType(tp1, tp2) as tp:
                toTextInfixType(tpnme.raw.BAR, tp1, tp2):
                    if tp.isSoft and printDebug: toText(tpnme.ZOR) else: toText(tpnme.raw.BAR)
            case EtaExpansion(tycon) as tp if not printDebug and appliedText(tp.asInstanceOf[HKLambda].resType).isEmpty:
                # don't eta contract if the application would be printed specially
                toText(tycon)
            case (tp: RefinedType) if defn.isFunctionType(tp) and not printDebug:
                toTextMethodAsFunction(
                    tp.refinedInfo,
                    isPure = Feature.pureFunsEnabled and not tp.typeSymbol.name.isImpureFunction,
                    refs = match tp.parent:
                        case CapturingType(_, cs): cs
                        case _: None
                )
            case (tp: TypeRef):
                if (tp.symbol.isAnonymousClass and not showUniqueIds): toText(tp.info)
                else if (tp.symbol.`is`(Param)):
                    match tp.prefix:
                    case (pre: ThisType) if pre.cls == tp.symbol.owner: nameString(tp.symbol)
                    case _: super.toText(tp)
                else: super.toText(tp)
            case ErasedValueType(tycon, underlying):
                "ErasedValueType(" ~ toText(tycon) ~ ", " ~ toText(underlying) ~ ")"
            case (tp: ClassInfo):
                if tp.cls.derivesFrom(defn.PolyFunctionClass):
                    match tp.member(nme.apply).info:
                    case (info: PolyType): toTextMethodAsFunction(info, isPure = False, refs = None)
                    case _: toTextParents(tp.parents) ~~ "{...}"
                else: toTextParents(tp.parents) ~~ "{...}"
            case JavaArrayType(elemtp): toText(elemtp) ~ "[]"
            case (tp: LazyRef) if not printDebug:
                try: toText(tp.ref)
                except Exception: "..."
            case (sel: cc.CaptureOps.PathSelectionProto): "?.{ " ~ toText(sel.selector) ~ "}"
            case AnySelectionProto: "a type that can be selected or applied"
            case (tp: SelectionProto):
                "?{ " ~ toText(tp.name) ~ Str(" ").provided(not tp.name.toSimpleName.last.isLetterOrDigit) ~ ": " ~ toText(tp.memberProto) ~ " }"
            case (tp: ViewProto): toText(tp.argType) ~ " ?=>? " ~ toText(tp.resultType)
            case FunProto(args, resultType) as tp:
                "[applied to (" ~ keywordText("using ").provided(tp.applyKind == ApplyKind.Using) ~ argsTreeText(args) ~ ") returning " ~ toText(resultType) ~ "]"
            case IgnoredProto(ignored): "?" ~ ("(ignored: " ~ toText(ignored) ~ ")").provided(printDebug)
            case PolyProto(targs, resultType) as tp:
                "[applied to [" ~ toTextGlobal(targs, ", ") ~ "] returning " ~ toText(resultType) ~ "]"
            case _: super.toText(tp)

    #[protected]# open def exprToText(tp: ExprType): Text = "=> " ~ toText(tp.resType)

    #[protected]# open def argsTreeText(args: List[untpd.Tree]): Text =
        match args:
        case dummyTreeOfType(tp) :: Nil if not tp.isRef(defn.NullClass) and not homogenizedView:
            toText(Constant(None)) ~ ": " ~ toText(tp)
        case _: toTextGlobal(args, ", ")

    #[protected]# open def blockToText[T <: Untyped](block: Block[T]): Text =
        blockText(block.stats :+ block.expr)

    #[protected]# open def blockText[T <: Untyped](trees: List[Tree[T]]): Text =
        inContextBracket(("{" ~ toText(trees, "\n") ~ "}").close)

    #[protected]# open def typeApplyText[T <: Untyped](tree: TypeApply[T]): Text =
        funText = toTextLocal(tree.fun)
        match tree.fun:
        case Select(New(tpt), nme.CONSTRUCTOR) if tpt.typeOpt.dealias.isInstanceOf[AppliedType]: funText  # type was already printed by toText(new)
        case _: funText ~ "[" ~ toTextGlobal(tree.args, ", ") ~ "]"

    #[protected]# open def toTextCore[T <: Untyped](tree: Tree[T]): Text =
        from .untpd import *

        def isLocalThis(tree: Tree) =
            match tree.typeOpt:
            case (tp: ThisType): tp.cls == ctx.owner.enclosingClass
            case _: False

        def optDotPrefix(tree: This) = optText(tree.qual)(_ ~ ".").provided(not isLocalThis(tree))

        def isInfix(op: Symbol) =
            """ Should a binary operation with this operator be printed infix?"""
            op.exists and (op.isDeclaredInfix or op.name.isOperatorName)

        def caseBlockText(tree: Tree): Text =
            match tree:
            case Block(stats, expr): toText(stats :+ expr, "\n")
            case expr: toText(expr)

        # Dotty deviation: called with an untpd.Tree, so cannot be a untpd.Tree[T] (seems to be a Scala2 problem to allow this)
        # More deviations marked below as // DD
        def enumText(tree: untpd.Tree) =  # DD
            match tree:
            case (_: untpd.GenFrom) | (_: untpd.GenAlias): toText(tree)
            case _: keywordStr("if ") ~ toText(tree)

        def forText(enums: List[untpd.Tree], expr: untpd.Tree, sep: String): Text =
            #[ DD ]# changePrec(GlobalPrec)(keywordStr("for ") ~ Text(enums `map` enumText, "; ") ~ sep ~ toText(expr))

        def cxBoundToText(bound: untpd.Tree): Text =  # DD
            match bound:
            case ContextBoundTypeTree(tpt, _, _): " : " ~ toText(tpt)
            case untpd.Function(_, tpt): " <% " ~ toText(tpt)

        def varianceText(mods: untpd.Modifiers) =
            if (mods.`is`(Covariant)): "+"
            else if (mods.`is`(Contravariant)): "-"
            else: ""

        def argText(arg: Tree): Text =
            match arg:
            case (arg: TypeBoundsTree): "?" ~ toTextGlobal(arg)
            case (arg: TypeTree):
                match arg.typeOpt:
                case (tp: TypeBounds): "?" ~ toTextGlobal(arg)
                case _: toTextGlobal(arg)
            case _: toTextGlobal(arg)

        def dropBlock(tree: Tree): Tree =
            match tree:
            case Block(Nil, expr): expr
            case _: tree

        def importText(expr: Tree, selectors: List[untpd.ImportSelector]) =
            def selectorText(sel: untpd.ImportSelector): Text =
                val id: Text =
                    if sel.isGiven: keywordText("given")
                    else:
                        match sel.imported.name:
                        case nme.WILDCARD: "*"
                        case nme.raw.STAR: "`*`"
                        case name: toText(name)

                val rename: Text = if sel.renamed.isEmpty: "" else: Str(" as ") ~ toText(sel.renamed)

                val bound: Text =
                    if sel.bound.isEmpty: ""
                    else if sel.isGiven: Str(" ") ~ toText(sel.bound)
                    else: Str(" : ") ~ toText(sel.bound)

                id ~ rename ~ bound

            val selectorsText: Text =
                match selectors:
                case (untpd.ImportSelector(name, EmptyTree, EmptyTree) as sel) :: Nil: selectorText(sel)
                case _: "{" ~ Text(selectors.map(selectorText), ", ") ~ "}"

            toTextLocal(expr) ~ "." ~ selectorsText

        match tree:
        case (id: Trees.SearchFailureIdent[_]):
            match tree.typeOpt:
            case (reason: Implicits.SearchFailureType):
                Str(id.explanation) ~ ("summon[" ~ toText(reason.clarify(reason.expectedType)) ~ "]").close
            case _: Str(id.explanation)
        case Ident(name) as id:
            txt =
                match tree.typeOpt:
                case (tp: NamedType) if name != nme.WILDCARD: toTextPrefixOf(tp) ~ selectionString(tp)
                case _: toText(name)

            if (isBackquoted(tree) and not homogenizedView): "`" ~ toText(name) ~ "`"
            else if (name.isTypeName): typeText(txt)
            else: txt
        case Select(qual, name) as tree:
            if (qual.isType): toTextLocal(qual) ~ "#" ~ typeText(toText(name))
            else:
                toTextLocal(qual) ~ ("." ~ nameIdText(tree) `provided` (name != nme.CONSTRUCTOR or printDebug))
        case (tree: This): optDotPrefix(tree) ~ keywordStr("this") ~ idText(tree)
        case Super(qual: This, mix): optDotPrefix(qual) ~ keywordStr("super") ~ optText(mix)("[" ~ _ ~ "]")
        case BinaryOp(l, op, r) if isInfix(op) and op.name.endsWith(":"):
            toTextLocal(l) ~ "." ~ toText(op.name) ~ "(" ~ toText(r) ~ ")"
        case BinaryOp(l, op, r) if isInfix(op):
            opPrec = parsing.precedence(op.name)
            changePrec(opPrec):
                atPrec(opPrec)(toText(l)) ~ " " ~ toText(op.name) ~ " " ~ atPrec(opPrec + 1)(toText(r))
        case Apply(fun, args) as app:
            if (fun.hasType and fun.symbol == defn.throwMethod):
                changePrec(GlobalPrec)(keywordStr("throw ") ~ toText(args.head))
            else:
                toTextLocal(fun) ~ "(" ~ Str("using ").provided(app.applyKind == ApplyKind.Using and not homogenizedView) ~ argsTreeText(args) ~ ")"
        case (tree: TypeApply): typeApplyText(tree)
        case Literal(c):
            match tree.typeOpt:
            case ConstantType(tc): toText(tc)
            case _: toText(c)
        case New(tpt):
            keywordStr("new ") ~ tpt.matchWith:
                case (tpt: Template): toTextTemplate(tpt, ofNew = True)
                case _: toTextLocal(tpt)
        case Typed(expr, tpt):
            changePrec(DotPrec):
                if isSpread(tree):
                    match expr:
                    case Ident(nme.WILDCARD_STAR):
                        # `_*` is used as a wildcard name to indicate a vararg splice pattern;
                        # avoid the double `*` in this case.
                        toText(expr)
                    case _: toText(expr) ~ "*"
                else:
                    exprText = toText(expr)
                    line = exprText.lastLine
                    colon = if not line.isEmpty and isOperatorPart(line.last): " :" else: ":"
                    exprText ~ colon ~ toText(tpt)
        case NamedArg(name, arg):
            toText(name) ~ (if name.isTermName and arg.isType: " : " else: " = ") ~ toText(arg)
        case Assign(lhs, rhs): changePrec(GlobalPrec)(toTextLocal(lhs) ~ " = " ~ toText(rhs))
        case closureDef(meth) if not printDebug:
            withEnclosingDef(meth)(meth.paramss.map(paramsText).foldRight(toText(meth.rhs))(_ ~ " => " ~ _))
        case (block: Block): blockToText(block)
        case If(cond, thenp, elsep):
            isInline = tree.isInstanceOf[Trees.InlineIf[?]]
            changePrec(GlobalPrec):
                keywordStr(if (isInline): "inline if " else: "if ") ~ toText(cond) ~ keywordText(" then").provided(not cond.isInstanceOf[Parens]) ~~ toText(thenp) ~ optText(elsep)(keywordStr(" else ") ~ _)
        case Closure(env, ref, target):
            "closure(" ~ (toTextGlobal(env, ", ") ~ " | " `provided` env.nonEmpty) ~ toTextGlobal(ref) ~ (":" ~ toText(target) `provided` (not target.isEmpty)) ~ ")"
        case Match(sel, cases):
            isInline = tree.isInstanceOf[Trees.InlineMatch[?]]
            if (sel.isEmpty and not isInline): blockText(cases)
            else:
                changePrec(GlobalPrec):
                    val selTxt: Text =
                        if (isInline): if (sel.isEmpty): keywordStr("implicit") else: keywordStr("inline ") ~ toText(sel)
                        else: toText(sel)

                    selTxt ~ keywordStr(" match ") ~ blockText(cases)
        case CaseDef(pat, guard, body):
            bodyText =
                match body:
                case (t: SubMatch): keywordStr(" if ") ~ toText(t)
                case t: " => " ~ caseBlockText(t)

            keywordStr("case ") ~ inPattern(toText(pat)) ~ optText(guard)(keywordStr(" if ") ~ _) ~ bodyText
        case Labeled(bind, expr):
            changePrec(GlobalPrec):
                toText(bind.name) ~ keywordStr("[") ~ toText(bind.symbol.info) ~ keywordStr("]: ") ~ toText(expr)
        case Return(expr, _ as `from`):
            sym = `from`.symbol
            if (sym.`is`(Label)):
                changePrec(GlobalPrec):
                    keywordStr("return[") ~ toText(sym.name) ~ keywordStr("]") ~ optText(expr)(" " ~ _)
            else: changePrec(GlobalPrec)(keywordStr("return") ~ optText(expr)(" " ~ _))
        case WhileDo(cond, body):
            changePrec(GlobalPrec)(keywordStr("while ") ~ toText(cond) ~ keywordStr(" do ") ~ toText(body))
        case Try(expr, cases, finalizer):
            changePrec(GlobalPrec):
                keywordStr("try ") ~ toText(expr) ~ optText(cases)(keywordStr(" catch ") ~ _) ~ optText(finalizer)(keywordStr(" finally ") ~ _)
        case Throw(expr): changePrec(GlobalPrec)(keywordStr("throw ") ~ toText(expr))
        case SeqLiteral(elems, elemtpt): "[" ~ toTextGlobal(elems, ",") ~ " : " ~ toText(elemtpt) ~ "]"
        case Inlined(call, bindings, body) as tree:
            bodyText = if bindings.isEmpty: toText(body) else: blockText(bindings :+ body)
            if homogenizedView or not ctx.settings.XprintInline.value: bodyText
            else if tree.inlinedFromOuterScope:
                literalText("{{") ~ literalText("/* inlined from outside */") ~ bodyText ~ literalText("}}")
            else:
                keywordText("{{") ~ keywordText("/* inlined from ") ~ toText(call) ~ keywordText(" */") ~ bodyText ~ keywordText("}}")
        case (tpt: untpd.DerivedTypeTree): "<derived typetree watching " ~ tpt.watched.showSummary() ~ ">"
        case (tree: TypeTree):
            typeText(toText(tree.typeOpt)) ~ Str("(inf)").provided(tree.isInferred and printDebug)
        case SingletonTypeTree(ref: Literal): toTextLocal(ref)
        case SingletonTypeTree(ref): toTextLocal(ref) ~ "." ~ keywordStr("type")
        case RefinedTypeTree(tpt, refines):
            if (defn.isFunctionSymbol(tpt.symbol) or tpt.symbol == defn.PolyFunctionClass) and tree.hasType and not printDebug:
                changePrec(GlobalPrec)(toText(tree.typeOpt))
            else: toTextLocal(tpt) ~ blockText(refines)
        case AppliedTypeTree(tpt, args):
            if (tpt.symbol == defn.orType and args.length == 2):
                changePrec(OrTypePrec)(toText(args(0)) ~ " | " ~ atPrec(OrTypePrec + 1)(toText(args(1))))
            else if (tpt.symbol == defn.andType and args.length == 2):
                changePrec(AndTypePrec)(toText(args(0)) ~ " & " ~ atPrec(AndTypePrec + 1)(toText(args(1))))
            else if defn.isFunctionSymbol(tpt.symbol) and tpt.isInstanceOf[TypeTree] and tree.hasType and not printDebug:
                changePrec(GlobalPrec)(toText(tree.typeOpt))
            else if tpt.symbol == defn.NamedTupleTypeRef.symbol and not printDebug and tree.typeOpt.exists:
                toText(tree.typeOpt)
            else:
                match args:
                case arg :: _ if arg.isTerm: toTextLocal(tpt) ~ "(" ~ Text(args.map(argText), ", ") ~ ")"
                case _: toTextLocal(tpt) ~ "[" ~ Text(args.map(argText), ", ") ~ "]"
        case LambdaTypeTree(tparams, body):
            changePrec(GlobalPrec)(paramsText(tparams) ~ " =>> " ~ toText(body))
        case TermLambdaTypeTree(params, body):
            changePrec(GlobalPrec)(paramsText(params) ~ " =>> " ~ toText(body))
        case MatchTypeTree(bound, sel, cases):
            changePrec(GlobalPrec):
                toText(sel) ~ keywordStr(" match ") ~ blockText(cases) ~ (" <: " ~ toText(bound) `provided` (not bound.isEmpty))
        case ImpureByNameTypeTree(tpt): "=> " ~ toTextLocal(tpt)
        case ByNameTypeTree(tpt): (if Feature.pureFunsEnabled: "-> " else: "=> ") ~ toTextLocal(tpt)
        case TypeBoundsTree(lo, hi, alias):
            if (lo `eq` hi) and alias.isEmpty: optText(lo)(" = " ~ _)
            else: optText(lo)(" >: " ~ _) ~ optText(hi)(" <: " ~ _) ~ optText(alias)(" = " ~ _)
        case Bind(name, body) as bind:
            toTextOwner(bind) ~ keywordText("given ").provided(tree.symbol.isOneOf(GivenOrImplicit) and not homogenizedView) ~ #[ Used for scala.quoted.Type in quote patterns (not pickled) ]# changePrec(InfixPrec)(nameIdText(bind) ~ " @ " ~ toText(body))
        case Alternative(trees): changePrec(OrPrec)(toText(trees, " | "))
        case UnApply(fun, implicits, patterns):
            extractor =
                match fun:
                case Select(extractor, name) if name.isUnapplyName: extractor
                case _: fun

            toTextLocal(extractor) ~ "(" ~ toTextGlobal(patterns, ", ") ~ ")" ~ ("(" ~ toTextGlobal(implicits, ", ") ~ ")" `provided` implicits.nonEmpty)
        case ValDef(_, _, _) as tree: valDefToText(tree)
        case DefDef(_, _, _, _) as tree: defDefToText(tree)
        case TypeDef(name, rhs) as tree:
            def typeDefText(tparamsText: => Text, rhsText: => Text) =
                dclTextOr(tree):
                    modText(tree.mods, tree.symbol, keywordStr("type"), isType = True) ~~ (varianceText(tree.mods) ~ typeText(nameIdText(tree))) ~ withEnclosingDef(tree)(tparamsText ~ rhsText)

            def recur(rhs: Tree, tparamsTxt: => Text, printMemberArgs: Boolean): Text =
                match rhs:
                case (impl: Template): templateText(tree, impl)
                case (rhs: TypeBoundsTree): typeDefText(tparamsTxt, toText(rhs))
                case LambdaTypeTree(tparams, body) if printMemberArgs: recur(body, paramsText(tparams), False)
                case (rhs: TypeTree) if isBounds(rhs.typeOpt): typeDefText(tparamsTxt, toText(rhs))
                case rhs: typeDefText(tparamsTxt, optText(rhs)(" = " ~ _))

            recur(rhs, "", True)
        case Import(expr, selectors) as tree:
            myCtx := myCtx.importContext(tree, tree.symbol)
            keywordText("import ") ~ importText(expr, selectors)
        case Export(expr, selectors): keywordText("export ") ~ importText(expr, selectors)
        case ExtMethods(paramss, mdefs):
            addParamssText(keywordText("extension "), paramss) ~ " " ~ (if mdefs.length == 1: toText(mdefs.head) else: blockText(mdefs))
        case (packageDef: PackageDef): packageDefText(packageDef)
        case (tree: Template): toTextTemplate(tree)
        case Annotated(arg, annot):
            def captureSet = CaptureSet(*annot.asInstanceOf[tpd.Tree].retainedSet.retainedElements)
            def toTextAnnot = toTextLocal(arg) ~~ annotText(annot.symbol.enclosingClass, annot)

            def toTextRetainsAnnot =
                try: changePrec(GlobalPrec)(toTextLocal(arg) ~ "^" ~ toTextCaptureSet(captureSet))
                except IllegalCaptureRef as ex: toTextAnnot

            if annot.symbol.maybeOwner.isRetains and Feature.ccEnabled and not printDebug and Phases.checkCapturesPhase.exists:  # might be missing on -Ytest-pickler
                toTextRetainsAnnot
            else: toTextAnnot
        case EmptyTree: "<empty>"
        case TypedSplice(t): if (printDebug): "[" ~ toText(t) ~ "]#TS#" else: toText(t)
        case ModuleDef(name, impl) as tree:
            withEnclosingDef(tree):
                modText(tree.mods, NoSymbol, keywordStr("object"), isType = False) ~~ nameIdText(tree) ~ toTextTemplate(impl)
        case SymbolLit(str): "'" + str
        case InterpolatedString(id, segments):
            def strText(str: Literal) = escapedString(str.const.stringValue)

            def segmentText(segment: Tree): Text =
                match segment:
                case Thicket(List(str: Literal, expr)): strText(str) ~ "{" ~ toTextGlobal(expr) ~ "}"
                case (str: Literal): strText(str)

            toText(id) ~ "\"" ~ Text(segments `map` segmentText, "") ~ "\""
        case Function(args, body) as fn:
            var implicitSeen: Boolean := False
            var isGiven: Boolean := False

            def argToText(arg: Tree) =
                match arg:
                case ValDef(name, tpt, _) as arg:
                    implicitText =
                        if ((arg.mods.`is`(Given))):
                            isGiven := True
                            ""
                        else if ((arg.mods.`is`(Implicit)) and not implicitSeen):
                            implicitSeen := True
                            keywordStr("implicit ")
                        else: ""

                    erasedText = if arg.mods.`is`(Erased): keywordStr("erased ") else: ""
                    implicitText ~ erasedText ~ toText(name) ~ optAscription(tpt)
                case _: toText(arg)

            argsText =
                match args:
                case (ValDef(_, tpt, _) as arg) :: Nil if tpt.isEmpty: argToText(arg)
                case _: "(" ~ Text(args.map(argToText), ", ") ~ ")"

            isPure =
                Feature.pureFunsEnabled and tree.matchWith:
                    case (tree: FunctionWithMods): not tree.mods.`is`(Impure)
                    case _: True

            argsText ~ " " ~ arrow(isGiven, isPure) ~ " " ~ toText(body)
        case PolyFunction(targs, body):
            targsText = "[" ~ Text(targs.map((arg: Tree) => toText(arg)), ", ") ~ "]"
            changePrec(GlobalPrec)(targsText ~ " => " ~ toText(body))
        case InfixOp(l, op, r):
            opPrec = parsing.precedence(op.name)
            changePrec(opPrec)(toText(l) ~ " " ~ toText(op) ~ " " ~ toText(r))
        case PostfixOp(l, op): changePrec(InfixPrec)(toText(l) ~ " " ~ toText(op))
        case PrefixOp(op, r): changePrec(DotPrec)(toText(op) ~ " " ~ toText(r))
        case Parens(t): "(" ~ toTextGlobal(t) ~ ")"
        case Tuple(ts): "(" ~ toTextGlobal(ts, ", ") ~ ")"
        case ForYield(enums, expr): forText(enums, expr, keywordStr(" yield "))
        case ForDo(enums, expr): forText(enums, expr, keywordStr(" do "))
        case GenFrom(pat, expr, checkMode):
            (Str("case ") `provided` (checkMode == untpd.GenCheckMode.FilterAlways)) ~ toText(pat) ~ " <- " ~ toText(expr)
        case GenAlias(pat, expr): toText(pat) ~ " = " ~ toText(expr)
        case ContextBounds(bounds, cxBounds):
            if sourceVersion.isAtLeast(`3.6`):
                def boundsText(bounds: Tree) =
                    match bounds:
                    case ContextBoundTypeTree(tpt, _, ownName):
                        toText(tpt) ~ (" as " ~ toText(ownName) `provided` (not ownName.isEmpty))
                    case bounds: toText(bounds)

                match cxBounds:
                case bound :: Nil: ": " ~ boundsText(bound)
                case _: ": {" ~ Text(cxBounds.map(boundsText), ", ") ~ "}"
            else: cxBounds.foldLeft(toText(bounds))((t, cxb) => t ~ cxBoundToText(cxb))
        case PatDef(mods, pats, tpt, rhs):
            modText(mods, NoSymbol, keywordStr("val"), isType = False) ~~ toText(pats, ", ") ~ optAscription(tpt) ~ optText(rhs)(" = " ~ _)
        case ParsedTry(expr, handler, finalizer):
            changePrec(GlobalPrec):
                keywordStr("try ") ~ toText(expr) ~ " " ~ keywordStr("catch") ~ " {" ~ toText(handler) ~ "}" ~ optText(finalizer)(keywordStr(" finally ") ~ _)
        case Number(digits, kind): digits
        case Thicket(trees): "Thicket {" ~~ toTextGlobal(trees, "\n") ~~ "}"
        case MacroTree(call): keywordStr("macro ") ~ toTextGlobal(call)
        case Quote(body, tags) as tree:
            tagsText =
                (keywordStr("<") ~ toTextGlobal(tags, ", ") ~ keywordStr(">")).provided(tree.tags.nonEmpty)

            exprTypeText =
                (keywordStr("[") ~ toTextGlobal(tpd.bodyType(tree.asInstanceOf[tpd.Quote])) ~ keywordStr("]")).provided:
                    printDebug and tree.typeOpt.exists

            open = if (body.isTerm): keywordStr("{") else: keywordStr("[")
            close = if (body.isTerm): keywordStr("}") else: keywordStr("]")
            keywordStr("'") ~ tagsText ~ exprTypeText ~ open ~ toTextGlobal(body) ~ close
        case Splice(expr):
            spliceTypeText =
                (keywordStr("[") ~ toTextGlobal(tree.typeOpt) ~ keywordStr("]")).provided:
                    printDebug and tree.typeOpt.exists

            keywordStr("$") ~ spliceTypeText ~ keywordStr("{") ~ toTextGlobal(expr) ~ keywordStr("}")
        case QuotePattern(bindings, body, quotes) as tree:
            quotesText = (keywordStr("<") ~ toText(quotes) ~ keywordStr(">")).provided(printDebug)

            bindingsText =
                bindings.map(binding => keywordStr("type ") ~ toText(binding.symbol.name) ~ toText(binding.symbol.info) ~ "; ").reduceLeft(_ ~~ _).provided:
                    bindings.nonEmpty

            open = if (body.isTerm): keywordStr("{") else: keywordStr("[")
            close = if (body.isTerm): keywordStr("}") else: keywordStr("]")
            keywordStr("'") ~ quotesText ~ open ~ bindingsText ~ toTextGlobal(body) ~ close
        case SplicePattern(pattern, typeargs, args):
            spliceTypeText =
                (keywordStr("[") ~ toTextGlobal(tree.typeOpt) ~ keywordStr("]")).provided:
                    printDebug and tree.typeOpt.exists

            keywordStr("$") ~ spliceTypeText ~ local:
                if typeargs.isEmpty and args.isEmpty: keywordStr("{") ~ inPattern(toText(pattern)) ~ keywordStr("}")
                else if typeargs.isEmpty: toText(pattern) ~ "(" ~ toTextGlobal(args, ", ") ~ ")"
                else:
                    toText(pattern) ~ "[" ~ toTextGlobal(typeargs, ", ") ~ "]" ~ "(" ~ toTextGlobal(args, ", ") ~ ")"
        case Hole(isTerm, idx, args, content):
            val (prefix, postfix) = if isTerm: ("{{{", "}}}") else: ("[[[", "]]]")
            argsText = toTextGlobal(args, ", ")
            contentText = toTextGlobal(content)
            tpeText = toTextGlobal(tree.typeOpt)
            prefix ~~ idx.toString ~~ "|" ~~ tpeText ~~ "|" ~~ argsText ~~ "|" ~~ contentText ~~ postfix
        case CapturesAndResult(refs, parent):
            changePrec(GlobalPrec)("^{" ~ Text(refs.map(toText), ", ") ~ "}" ~ toText(parent))
        case UseRef(ref, initially): toText(ref) ~~ (Str("initially") `provided` initially)
        case ContextBoundTypeTree(tycon, pname, ownName):
            toText(pname) ~ " : " ~ toText(tycon) ~ (" as " ~ toText(ownName) `provided` (not ownName.isEmpty))
        case _: tree.fallbackToText(self)

    override #[protected]# open def toTextCapturing(tp: Type, refs: GeneralCaptureSet, boxText: Text): Text =
        match tp:
        case (tp: AppliedType) if defn.isFunctionSymbol(tp.typeSymbol) and not printDebug:
            boxText ~ toTextFunction(tp, refs)
        case (tp: RefinedType) if isPrintableFunctionType(tp):
            boxText ~ toTextMethodAsFunction(tp.refinedInfo, isPure = not tp.typeSymbol.name.isImpureFunction, refs)
        case _: super.toTextCapturing(tp, refs, boxText)

    override open def toText[T <: Untyped](tree: Tree[T]): Text =
        if MagicPrinter.isMagic(tree): MagicPrinter(self).toText(tree.asInstanceOf[untpd.Tree])
        else: toTextAsScala(tree)

    open def toTextAsScala[T <: Untyped](tree: Tree[T]): Text =
        """ The tree printed in Scala syntax, even if it comes from a Magic source"""
        controlled:
            from .untpd import *
            var txt := toTextCore(tree)
            def suppressTypes = tree.isType or tree.isDef or #[ don't print types of types or defs ]# homogenizedView and ctx.mode.`is`(Mode.Pattern)

            # When comparing pickled info, disregard types of patterns.
            # The reason is that GADT matching can rewrite types of pattern trees
            # without changing the trees themselves. (see Typer.typedCase.indexPatterns.transform).
            # But then pickling and unpickling the original trees will yield trees
            # with the original types before they are rewritten, which causes a discrepancy.

            def suppressPositions =
                match tree:
                case (_: WithoutTypeOrPos[_]) | (_: TypeTree): True  # TypeTrees never have an interesting position
                case _: False

            if (ctx.settings.XprintTypes.value and tree.hasType):
                # add type to term nodes; replace type nodes with their types unless -Yprint-pos is also set.
                tp1 =
                    match tree.typeOpt:
                    case (tp: TermRef) if tree.isInstanceOf[RefTree] and not tp.denot.isOverloaded: tp.underlying
                    case tp: tp

                tp2 =
                    tp = tp1.tryNormalize
                    if (tp != NoType): tp else: tp1

                tp3 =
                    if (homogenizedView and tree.isInstanceOf[If | Match | Annotated | Block | CaseDef]):
                        # Types of non-leaf trees are not pickled but reconstructed when
                        # unpickled using the TypeAssigner. Sometimes, this requires choosing
                        # arbitrarily between two =:= types (e.g., when typing an `if`, where
                        # one branch is typed with a type alias and the other with a
                        # dealiased version of the same type) and we cannot guarantee that
                        # the same choice was made by the original Typer (e.g., because the
                        # original choice involved type variables). So we need to get rid of
                        # any alias in these types to make -Ytest-pickler work (the list of
                        # types in the isInstanceOf check above is conservative and might
                        # need to be expanded).
                        dealiasMap =
                            new TypeMap:
                                def apply(tp: Type) = mapOver(tp.dealias)

                        dealiasMap(tp2)
                    else: tp2

                if (not suppressTypes): txt := ("<" ~ txt ~ ":" ~ toText(tp3) ~ ">").close
                else if (tree.isType and not homogenizedView): txt := toText(tp3)
            if (not suppressPositions):
                if (printPos):
                    posStr =
                        if (homogenizedView or debugPos):
                            if (tree.isInstanceOf[MemberDef]): Str(s"{tree.source}{tree.span}")
                            else: Str(s"{tree.source}{tree.span.toSynthetic}")
                        else: "<" ~ toText(tree.sourcePos) ~ ">"

                    clsStr = ""  #if (tree.isType) tree.getClass.toString else ""
                    txt := (txt ~ "@" ~ posStr ~ clsStr).close
                if (ctx.settings.YprintPosSyms.value and tree.isDef):
                    txt := (txt ~ s"@@({tree.symbol.name}=" ~ tree.symbol.sourcePos.toString ~ ")").close
            if (ctx.settings.YshowTreeIds.value): txt := (txt ~ "#" ~ tree.uniqueId.toString).close
            match tree:
            case Block(_, _) | Template(_, _, _, _): txt
            case _: txt.close

    extension (mdef: untpd.DefTree):
        open def mods: untpd.Modifiers =
            """ Print modifiers from symbols if tree has type, overriding the behavior in Trees."""
            if mdef.hasType: Modifiers(mdef.symbol) else: mdef.rawMods

    private def Modifiers(sym: Symbol): Modifiers =
        untpd.Modifiers(
            sym.flagsUNSAFE & (if (sym.isType): ModifierFlags | VarianceFlags else: ModifierFlags),
            if (sym.privateWithin.exists): sym.privateWithin.asType.name else: tpnme.EMPTY,
            sym.annotationsUNSAFE.filterNot(ann => dropAnnotForModText(ann.symbol)).map(_.tree)
        )

    #[protected]# open def dropAnnotForModText(sym: Symbol): Boolean = sym == defn.BodyAnnot
    #[protected]# open def optAscription[T <: Untyped](tpt: Tree[T]): Text = optText(tpt)(": " ~ _)

    private def idText(tree: untpd.Tree): Text =
        (if showUniqueIds and tree.hasType and tree.symbol.exists: s"#{tree.symbol.id}" else: "") ~ local:
            if showNestingLevel:
                match tree.typeOpt:
                case (tp: NamedType) if not tp.symbol.isStatic: s"%{tp.symbol.nestingLevel}"
                case (tp: TypeVar): s"%{tp.nestingLevel}"
                case (tp: TypeParamRef):
                    match ctx.typerState.constraint.typeVarOfParam(tp):
                    case (tvar: TypeVar): s"%{tvar.nestingLevel}"
                    case _: ""
                case _: ""
            else: ""

    private def useSymbol(tree: untpd.Tree) =
        tree.hasType and tree.symbol.exists and ctx.settings.YprintSyms.value

    #[protected]# open def nameIdText[T <: Untyped](tree: NameTree[T]): Text =
        if tree.hasType and tree.symbol.exists and tree.symbol.isType == tree.name.isTypeName:
            nameString(tree.symbol)
        else: toText(tree.name) ~ idText(tree)

    private def toTextOwner(tree: Tree[?]) =
        "[owner = " ~ tree.symbol.maybeOwner.show ~ "]" `provided` ctx.settings.YprintDebugOwners.value

    #[protected]# open def dclTextOr[T <: Untyped](tree: Tree[T])(treeText: => Text): Text =
        toTextOwner(tree) ~ (if (useSymbol(tree)): annotsText(tree.symbol) ~~ dclText(tree.symbol) else: treeText)

    open def paramsText[T <: Untyped](params: ParamClause[T]): Text =
        match (params: @unchecked):
        case Nil: "()"
        case untpd.ValDefs((vparam :: _) as vparams):
            "(" ~ keywordText("using ").provided(vparam.mods.`is`(Given)) ~ toText(vparams, ", ") ~ ")"
        case untpd.TypeDefs(tparams): "[" ~ toText(tparams, ", ") ~ "]"

    open def addParamssText[T <: Untyped](leading: Text, paramss: List[ParamClause[T]]): Text =
        paramss.foldLeft(leading)((txt, params) => txt ~ paramsText(params))

    #[protected]# open def valDefToText[T <: Untyped](tree: ValDef[T]): Text =
        dclTextOr(tree):
            modText(tree.mods, tree.symbol, keywordStr(if (tree.mods.`is`(Mutable)): "var" else: "val"), isType = False) ~~ valDefText(nameIdText(tree)) ~ optAscription(tree.tpt) ~ withEnclosingDef(tree)(rhsValDef(tree))

    #[protected]# open def defDefToText[T <: Untyped](tree: DefDef[T]): Text =
        from .untpd import *
        dclTextOr(tree):
            defKeyword = modText(tree.mods, tree.symbol, keywordStr("def"), isType = False)
            isExtension = tree.hasType and tree.symbol.`is`(ExtensionMethod)
            withEnclosingDef(tree):
                coreSig =
                    if isExtension:
                        paramss =
                            if tree.name.isRightAssocOperatorName:
                                # If you change the names of the clauses below, also change them in right-associative-extension-methods.md
                                # we have the following encoding of tree.paramss:
                                #   (leftTyParams ++ leadingUsing
                                #      ++ rightTyParams ++ rightParam
                                #      ++ leftParam ++ trailingUsing ++ rest)
                                #   e.g.
                                #     extension [A](using B)(c: C)(using D)
                                #       def %:[E](f: F)(g: G)(using H): Res = ???
                                #   will have the following values:
                                #   - leftTyParams = List(`[A]`)
                                #   - leadingUsing = List(`(using B)`)
                                #   - rightTyParams = List(`[E]`)
                                #   - rightParam = List(`(f: F)`)
                                #   - leftParam = List(`(c: C)`)
                                #   - trailingUsing = List(`(using D)`)
                                #   - rest = List(`(g: G)`, `(using H)`)
                                # we need to swap (rightTyParams ++ rightParam) with (leftParam ++ trailingUsing)
                                val (leftTyParams, rest1) =
                                    match tree.paramss:
                                    case fst :: tail if isTypeParamClause(fst): (List(fst), tail)
                                    case other: (List(), other)
                                val (leadingUsing, rest2) = rest1.span(isUsingClause)
                                val (rightTyParams, rest3) = rest2.span(isTypeParamClause)
                                val (rightParam, rest4) = rest3.splitAt(1)
                                val (leftParam, rest5) = rest4.splitAt(1)
                                val (trailingUsing, rest6) = rest5.span(isUsingClause)
                                if leftParam.nonEmpty:
                                    leftTyParams ::: leadingUsing ::: leftParam ::: trailingUsing ::: rightTyParams ::: rightParam ::: rest6
                                else: tree.paramss
                                # it wasn't a binary operator, after all.
                            else: tree.paramss

                        trailingParamss = paramss.dropWhile(isUsingOrTypeParamClause).drop(1).dropWhile(isUsingClause)
                        leadingParamss = paramss.take(paramss.length - trailingParamss.length)
                        addParamssText(
                            addParamssText(keywordStr("extension "), leadingParamss) ~~ (defKeyword ~~ valDefText(nameIdText(tree))).close,
                            trailingParamss
                        )
                    else: addParamssText(defKeyword ~~ valDefText(nameIdText(tree)), tree.paramss)

                coreSig ~ optAscription(tree.tpt) ~ rhsDefDef(tree)

    #[protected]# open def rhsValDef[T <: Untyped](tree: ValDef[T]): Text =
        """ Inspect the rhs of a ValDef, overridden in OutlinePrinter"""
        optText(tree.rhs)(" = " ~ _)

    #[protected]# open def rhsDefDef[T <: Untyped](tree: DefDef[T]): Text =
        """ Inspect the rhs of a DefDef, overridden in OutlinePrinter"""
        optText(tree.rhs)(" = " ~ keywordText("macro ").provided(tree.symbol.isScala2Macro) ~ _)

    #[protected]# open def toTextTemplate(impl: Template, ofNew: Boolean = False): Text =
        val Template(DefDef(_, paramss, _, _) as constr, _, _self_, _) = impl

        tparamsTxt =
            withEnclosingDef(constr):
                paramsText(constr.leadingTypeParams) `provided` constr.leadingTypeParams.nonEmpty

        primaryConstrs = if (constr.rhs.isEmpty): Nil else: constr :: Nil

        val prefix: Text =
            if (constr.trailingParamss.isEmpty or primaryConstrs.nonEmpty): tparamsTxt
            else:
                var modsText := modText(constr.mods, constr.symbol, "", isType = False)
                if (not modsText.isEmpty): modsText := " " ~ modsText
                if (constr.mods.hasAnnotations and not constr.mods.hasFlags): modsText := modsText ~~ " this"

                ctorParamss =
                    # for fake `(x$1: Unit): Foo` constructor, don't print the param (span is not reconstructed correctly)
                    if constr.symbol.isAllOf(JavaParsers.fakeFlags): Nil else: constr.trailingParamss

                withEnclosingDef(constr)(addParamssText(tparamsTxt ~~ modsText, ctorParamss))

        parentsText = Text(impl.parents.map(constrText), if (ofNew): keywordStr(" with ") else: ", ")
        derivedText = Text(impl.derived.map(toText(_)), ", ")

        selfText =
            local:
                selfName = if (_self_.name == nme.WILDCARD): keywordStr("this") else: _self_.name.toString
                (selfName ~ optText(_self_.tpt)(": " ~ _) ~ " =>").close
            .provided(not _self_.isEmpty)

        body =
            if (ctx.settings.YtestPickler.value):
                # Pickling/unpickling reorders the body members, so we need to homogenize
                val (params, rest) =
                    impl.body.partition:
                        case (stat: TypeDef): stat.symbol.`is`(Param)
                        case (stat: ValOrDefDef):
                            sym = stat.symbol
                            sym.`is`(ParamAccessor) and not sym.isSetter or sym.isAllOf(JavaParsers.fakeFlags | Param)
                        case _: False

                params0 =
                    if constr.symbol.isAllOf(JavaParsers.fakeFlags):
                        # filter out fake param accessors
                        params.filterNot(_.symbol.isAllOf(JavaParsers.fakeFlags | Param))
                    else: params

                params0 ::: rest
            else: impl.body

        bodyText = inContextBracket(" {" ~~ selfText ~ toTextGlobal(primaryConstrs ::: body, "\n") ~ "}")
        prefix ~ keywordText(" extends").provided(not ofNew and impl.parents.nonEmpty) ~~ parentsText ~ keywordText(" derives").provided(impl.derived.nonEmpty) ~~ derivedText ~ bodyText

    #[protected]# open def templateText(tree: TypeDef, impl: Template): Text =
        kw = if tree.mods.`is`(Trait): "trait" else: "class"
        decl = modText(tree.mods, tree.symbol, keywordStr(kw), isType = True)
        # ~ (if (tree.hasType && printDebug) i"[decls = ${tree.symbol.info.decls}]" else "") // uncomment to enable
        (decl ~~ typeText(nameIdText(tree)) ~ withEnclosingDef(tree)(toTextTemplate(impl)))

    #[protected]# open def toTextPackageId[T <: Untyped](pid: Tree[T]): Text =
        if (homogenizedView and pid.hasType): toTextLocal(pid.typeOpt) else: toTextLocal(pid)

    #[protected]# open def packageDefText(tree: PackageDef): Text =
        statsText =
            match tree.stats:
            case (pdef: PackageDef) :: Nil: toText(pdef)
            case _: inContextBracket(toTextGlobal(tree.stats, "\n"))

        bodyText = if (currentPrecedence == TopLevelPrec): "\n" ~ statsText else: " {" ~ statsText ~ "}"
        keywordStr("package ") ~ toTextPackageId(tree.pid) ~ bodyText

    #[protected]# open def constrText(tree: untpd.Tree): Text =
        toTextLocal(tree).stripPrefix(keywordStr("new "))
    """ Textual representation of an instance creation expression without the leading `new`"""
    # DD

    override open def annotText(annot: Annotation): Text = annotText(annot.symbol, annot.tree)

    #[protected]# open def annotText(sym: Symbol, tree: untpd.Tree): Text =
        def recur(t: untpd.Tree): Text =
            match t:
            case Apply(fn, Nil): recur(fn)
            case Apply(fn, args):
                explicitArgs = args.filterNot(untpd.stripNamedArg(_).symbol.name.`is`(DefaultGetterName))
                recur(fn) ~ "(" ~ toTextGlobal(explicitArgs, ", ") ~ ")"
            case TypeApply(fn, args): recur(fn) ~ "[" ~ toTextGlobal(args, ", ") ~ "]"
            case Select(qual, nme.CONSTRUCTOR): recur(qual)
            case Ident(tpnme.BOUNDTYPE_ANNOT) as id: "@" ~ toText(id.symbol.name)
            case New(tpt): recur(tpt)
            case (t: tpd.TypeTree) if t.tpe.isInstanceOf[AppliedType]: "@" ~ toText(t.tpe)
            case _:
                annotSym = sym.orElse(tree.symbol.enclosingClass)
                if annotSym.exists: annotText(annotSym) else: s"@{t.show}"

        recur(tree)

    #[protected]# override open def annotText(sym: Symbol): Text =
        if sym == defn.ConsumeAnnot: "consume" else: super.annotText(sym)

    #[protected]# override open def specialAnnotText(sym: ClassSymbol, tp: Type): Text =
        if sym == defn.ConsumeAnnot: keywordText("consume ").provided(tp.hasAnnotation(sym))
        else: super.specialAnnotText(sym, tp)

    #[protected]# open def modText(mods: untpd.Modifiers, sym: Symbol, kw: String, isType: Boolean): Text =  # DD
        suppressKw = if (enclDefIsClass): mods.isAllOf(LocalParam) else: mods.`is`(Param)

        var flagMask :=
            if (ctx.settings.YdebugFlags.value): AnyFlags
            else if (suppressKw): PrintableFlags(isType) &~ Private
            else: PrintableFlags(isType)

        if (homogenizedView and mods.flags.isTypeFlags): flagMask &~= GivenOrImplicit  # drop implicit/given from classes
        rawFlags = if (sym.exists): sym.flagsUNSAFE else: mods.flags
        if (rawFlags.`is`(Param)): flagMask := flagMask &~ Given
        flags = rawFlags & flagMask
        var flagsText := toTextFlags(sym, flags)
        if sym.isUpdateMethod: flagsText ~~= keywordStr("update")

        annotTexts =
            if sym.exists: sym.annotationsUNSAFE.filterNot(ann => dropAnnotForModText(ann.symbol)).map(toText)
            else:
                mods.annotations.filterNot(tree => dropAnnotForModText(tree.symbol)).map(annotText(NoSymbol, _))

        Text(annotTexts, " ") ~~ flagsText ~~ (Str(kw) `provided` (not suppressKw))

    open def optText(name: Name)(encl: Text => Text): Text =
        if (name.isEmpty): "" else: encl(toText(name))

    open def optText[T <: Untyped](tree: Tree[T])(encl: Text => Text): Text =
        if (tree.isEmpty): "" else: encl(toText(tree))

    open def optText[T <: Untyped](tree: List[Tree[T]])(encl: Text => Text): Text =
        if (tree.exists(not _.isEmpty)): encl(blockText(tree)) else: ""

    override #[protected]# open def treatAsTypeParam(sym: Symbol): Boolean = sym.`is`(TypeParam)

    override #[protected]# open def treatAsTypeArg(sym: Symbol): Boolean =
        sym.isType and (sym.isAllOf(ProtectedLocal))
        and (sym.allOverriddenSymbols `exists` (_.`is`(TypeParam)))

    override open def toText(sym: Symbol): Text =
        if (sym.isImport):
            match sym.infoOrCompleter:
            case (info: (_: Namer).Completer): return info.original.show
            case (info: ImportType): return s"import {info.expr.show}"
            case _: ()

        def name =
            if (printDebug): nameString(sym)
            else if sym.`is`(Package): fullNameString(sym)
            else if (sym.`is`(ModuleClass) and sym.isPackageObject and sym.name.stripModuleClassSuffix == tpnme.PACKAGE):
                nameString(sym.owner.name)
            else if (sym.`is`(ModuleClass) and sym.isTopLevelDefinitionsObject): nameString(sym.owner.name)
            else if (sym.`is`(ModuleClass)): nameString(sym.name.stripModuleClassSuffix) + idString(sym)
            else if (hasMeaninglessName(sym)): simpleNameString(sym.owner) + idString(sym)
            else: nameString(sym)

        if sym.`is`(ModuleClass) and sym.isTopLevelDefinitionsObject:
            "the top-level definitions in package " + nameString(sym.owner.name)
        else:
            (keywordText(kindString(sym)) ~~ (if (sym.isAnonymousClass): toTextParents(sym.info.parents) ~~ "{...}" else: typeText(name))).close

    override open def kindString(sym: Symbol): String =
        """ String representation of symbol's kind."""
        flags = sym.flagsUNSAFE
        if (flags.`is`(Package)): "package"
        else if (sym.isPackageObject): s"package {moduleStr(sym)}"
        else if flags.`is`(Given) and sym.isMagic: "witness"
        else if (flags.`is`(Module)): moduleStr(sym)
        else if (sym.isClassConstructor): "constructor"
        else: super.kindString(sym)

    override #[protected]# open def keyString(sym: Symbol): String =
        """ String representation of symbol's definition keyword"""
        flags = sym.flagsUNSAFE
        if (sym.isType and sym.owner.isTerm): ""
        else if (sym.isPackageObject): "package object"
        else if (flags.`is`(Module) and flags.`is`(Case)): "case object"
        else if (sym.isClass and flags.`is`(Case)): "case class"
        else: super.keyString(sym)

    override open def toTextFlags(sym: Symbol): Text =
        if (ctx.settings.YdebugFlags.value): super.toTextFlags(sym)
        else:
            var flags := sym.flagsUNSAFE
            if (flags.`is`(TypeParam)): flags := flags &~ Protected
            toTextFlags(sym, flags & PrintableFlags(sym.isType))

    override open def toText(denot: Denotation): Text =
        match denot:
        case (denot: MultiDenotation): Text(denot.alternatives.map(dclText), " <and> ")
        case NoDenotation: "NoDenotation"
        case _: if (denot.symbol.exists): toText(denot.symbol) else: "some " ~ toText(denot.info)

    override open def plain: PlainPrinter = new PlainPrinter(_ctx)
