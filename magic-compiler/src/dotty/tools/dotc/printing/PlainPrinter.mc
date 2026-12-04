# package dotty.tools.dotc
# package printing
from .core import *
from .Texts import *
from .Types import *
from .Flags import *
from .Names import *
from .Symbols import *
from .NameOps import *
from .Constants import *
from .Denotations import *
from .StdNames import *
from .Contexts import *
from .Scopes import Scope
from .Denotations import Denotation
from .Annotations import Annotation
from .StdNames import nme
from .ast.Trees import *
from .typer.Implicits import *
from .typer import ImportInfo
from .Variances import varianceSign
from .util import Chars, SourcePosition
from scala.annotation import switch
from .config import Config, Feature
from .ast import tpd, untpd
from .cc import *
from .cc.Capability import Capabilities
from .cc.CaptureOps import boxed, classifier, derivesFromCapSet, derivesFromCapability, derivesFromStateful, isBoxed, isCapsAnyRef, isRetainsLike, retainedElementsRaw, toCapability
from .CaptureSet import Mutability
from .Capabilities import *

open class PlainPrinter(_ctx: Context) extends Printer:
    open def printerContext: Context = _ctx.addMode(Mode.Printing)
    """ The context of all public methods in Printer and subclasses.
        Overridden in RefinedPrinter.
    """

    #[protected]# witness def given_Context[DummyToEnforceDef]: Context = printerContext
    #[protected]# open def printDebug = ctx.settings.YprintDebug.value

    #[protected]# open def ccVerbose = ctx.settings.YccVerbose.value
    """ Print local roots as <any hiding ...>"""

    private var elideCapabilityCaps := False
    """ Elide redundant ^ and ^{any.rd} when printing instances of Capability
        classes. Gets set when singletons are printed as `(x: T)` to reduce verbosity.
    """

    private var openRecs: List[RecType] := Nil
    #[protected]# open def maxToTextRecursions: Int = 100
    #[protected]# open def showUniqueIds = ctx.settings.uniqid.value or Printer.debugPrintUnique
    #[protected]# open def showNestingLevel = ctx.settings.YprintLevel.value
    #[protected]# def limiter: MessageLimiter = ctx.property(MessageLimiter).get
    #[protected]# open def controlled(op: => Text): Text = limiter.controlled(op)

    open def Str(str: String): Str =
        limiter.register(str)
        Texts.Str(str)

    witness val stringToText: Conversion[String, Text] = Str(_)

    #[protected]# open def homogenizedView: Boolean = ctx.settings.YtestPickler.value
    """ If true, tweak output so it is the same before and after pickling"""

    #[protected]# open def debugPos: Boolean = ctx.settings.YdebugPos.value

    open def homogenize(tp: Type): Type =
        if (homogenizedView):
            match tp:
            case (tp: ThisType) if tp.cls.`is`(Package) and not tp.cls.isEffectiveRoot:
                requiredPackage(tp.cls.fullName).termRef
            case (tp: TypeVar) if tp.isInstantiated: homogenize(tp.instanceOpt)
            case AndType(tp1, tp2): homogenize(tp1) & homogenize(tp2)
            case OrType(tp1, tp2): homogenize(tp1) | homogenize(tp2)
            case AnnotatedType(parent, annot) if not ctx.mode.`is`(Mode.Type) and annot.symbol == defn.UncheckedVarianceAnnot or annot.symbol.isRetainsLike:
                homogenize(parent)
            case (tp: SkolemType): homogenize(tp.info)
            case (tp: LazyRef): homogenize(tp.ref)
            case AppliedType(tycon, args) as tp:
                if (defn.isCompiletimeAppliedType(tycon.typeSymbol)): tp.tryCompiletimeConstantFold
                else if not tycon.typeSymbol.isOpaqueAlias: tycon.dealias.appliedTo(args)
                else: tp
            case (tp: NamedType): tp.reduceProjection
            case _: tp
        else: tp

    private def sameBound(lo: Type, hi: Type): Boolean =
        try: lo `frozen_=:=` hi
        except Exception as ex: False

    private def homogenizeArg(tp: Type) =
        match tp:
        case TypeBounds(lo, hi) if homogenizedView and sameBound(lo, hi): homogenize(hi)
        case _: tp

    private def selfRecName(n: Int) = s"z{n}"

    #[protected]# open def hasMeaninglessName(sym: Symbol): Boolean =  # x$1  # this  # package
        """ If the name of the symbol's owner should be used when you care about
            seeing an interesting name: in such cases this symbol is e.g. a method
            parameter with a synthetic name, a constructor named "this", an object
            "package", etc.  The kind string, if non-empty, will be phrased relative
            to the name of the owner.
        """
        (sym.`is`(Param) and sym.owner.isSetter or sym.isClassConstructor or (sym.name == nme.PACKAGE))

    open def nameString(name: Name): String =
        if (name `eq` tpnme.FromJavaObject) and not printDebug: nameString(tpnme.Object) else: name.toString

    open def toText(name: Name): Text = Str(nameString(name))

    #[protected]# open def refinementNameString(tp: RefinedType): String = nameString(tp.refinedName)
    """ String representation of a name used in a refinement
        In refined printing this undoes type parameter expansion
    """

    open def toTextRefinement(rt: RefinedType): Text =
        """ String representation of a refinement"""
        keyword =
            match rt.refinedInfo:
            case (_: ExprType) | (_: MethodOrPoly): "def "
            case (_: TypeBounds): "type "
            case (_: TypeProxy): "val "
            case _: ""

        (keyword ~ refinementNameString(rt) ~ toTextRHS(rt.refinedInfo)).close

    #[protected]# open def argText(arg: Type, isErased: Boolean = False): Text =
        keywordText("erased ").provided(isErased) ~ specialAnnotText(defn.ConsumeAnnot, arg) ~ homogenizeArg(arg).matchWith:
            case (arg: TypeBounds): "?" ~ toText(arg)
            case arg: toText(arg)

    #[protected]# open def argsText(args: List[Type]): Text =
        """ Pretty-print comma-separated type arguments for a constructor to be inserted among parentheses or brackets
           (hence with `GlobalPrec` precedence).
        """
        atPrec(GlobalPrec)(Text(args.map(argText(_)), ", "))

    private def refinementChain(tp: Type): List[Type] =
        """ The longest sequence of refinement types, starting at given type
            and following parents.
        """
        tp :: tp.matchWith:
            case (tp: RefinedType): refinementChain(tp.parent.stripTypeVar)
            case _: Nil

    private lazy val printWithoutPrefix: Set[Symbol] =
        """ Direct references to these symbols are printed without their prefix for convenience.
            They are either aliased in scala.Predef or in the scala package object, as well as `Object`
        """
        (defn.ScalaPredefModule.termRef.typeAliasMembers ++ defn.ScalaPackageObject.termRef.typeAliasMembers).map(_.info.classSymbol).toSet + defn.ObjectClass + defn.FromJavaObjectSymbol

    open def toTextCaptureSet(cs: CaptureSet): Text =  #HiddenSets can be cyclic
        if printDebug and ctx.settings.YccDebug.value and not cs.isConst and not cs.isInstanceOf[CaptureSet.HiddenSet]:
            cs.toString
        else if cs == CaptureSet.Fluid: "<fluid>"
        else:
            idTxt = Str(s"#{cs.asVar.id}").provided(showUniqueIds and not cs.isConst)

            val core: Text =
                if not cs.isConst and cs.elems.isEmpty: cs.asVar.repr.show ~ idTxt
                else:
                    Str("'").provided(ccVerbose and not cs.isConst) ~ "{" ~ Text(cs.processElems(_.toList.map(toTextCapability)), ", ") ~ "}" ~ Str(".reader").provided(ccVerbose and cs.mutability == Mutability.Reader) ~ idTxt

            core ~ cs.optionalInfo

    private def toTextRetainedElem(ref: Type): Text =
        match ref:
        case (c: Capability): toTextCapability(c)
        case _:
            try: toTextCapability(ref.toCapability)
            except: toText(ref)

    private def toTextRetainedElems(refs: List[Type]): Text =
        "{" ~ Text(refs.map(ref => toTextRetainedElem(ref)), ", ") ~ "}"

    type GeneralCaptureSet = CaptureSet | List[Type]

    #[protected]# open def isElidableUniversal(refs: GeneralCaptureSet): Boolean =
        match refs:
        case (refs: CaptureSet):
            not refs.elems.isEmpty and refs.elems.forall:
                case (_: LocalCap): True
                case GlobalAny: True
                case _: False
            and not ccVerbose
        case ref :: Nil: ref.isCapsAnyRef
        case _: False

    #[protected]# open def toTextGeneralCaptureSet(refs: GeneralCaptureSet): Text =
        match refs:
        case (refs: CaptureSet): toTextCaptureSet(refs)
        case (refs: List[Type]): toTextRetainedElems(refs)

    #[protected]# open def toTextCapturing(parent: Type, refs: GeneralCaptureSet, boxText: Text): Text =
        """ Print capturing type, overridden in RefinedPrinter to account for
            capturing function types.
        """
        changePrec(InfixPrec):
            boxText ~ toTextLocal(parent) ~ "^" ~ toTextGeneralCaptureSet(refs).provided(not isElidableUniversal(refs) or ccVerbose)

    open def toText(tp: Type): Text =
        controlled:
            match homogenize(tp):
            case (tp: TypeType): toTextRHS(tp)
            case (tp: TermRef) if not tp.denotationIsCurrent and not homogenizedView or tp.symbol.`is`(Module) or tp.symbol.name == nme.IMPORT:  # always print underlying when testing picklers
                toTextRef(tp) ~ ".type"
            case (tp: TermRef) if tp.denot.isOverloaded: "<overloaded " ~ toTextRef(tp) ~ ">"
            case (tp: TypeRef):
                if (printWithoutPrefix.contains(tp.symbol)): selectionString(tp)
                else: toTextPrefixOf(tp) ~ selectionString(tp)
            case (tp: TypeParamRef):
                suffix =
                    if showNestingLevel:
                        tvar = ctx.typerState.constraint.typeVarOfParam(tp)
                        if tvar.exists: s"#{tvar.asInstanceOf[TypeVar].nestingLevel.toString}" else: ""
                    else: ""

                ParamRefNameString(tp) ~ hashStr(tp.binder) ~ suffix
            case (tp: SingletonType): toTextSingleton(tp)
            case FlexibleType(tpe): "(" ~ toText(tpe) ~ ")?"
            case AppliedType(tycon, args): (toTextLocal(tycon) ~ "[" ~ argsText(args) ~ "]").close
            case (tp: RefinedType):
                val parent :: (refined: List[RefinedType @unchecked]) = (refinementChain(tp).reverse: @unchecked)
                toTextLocal(parent) ~ "{" ~ Text(refined `map` toTextRefinement, "; ").close ~ "}"
            case (tp: RecType):
                try:
                    openRecs := tp :: openRecs
                    "{" ~ selfRecName(openRecs.length) ~ " => " ~ toTextGlobal(tp.parent) ~ "}"
                finally: openRecs := openRecs.tail
            case AndType(tp1, tp2):
                changePrec(AndTypePrec)(toText(tp1) ~ " & " ~ atPrec(AndTypePrec + 1)(toText(tp2)))
            case OrType(tp1, tp2):
                changePrec(OrTypePrec)(toText(tp1) ~ " | " ~ atPrec(OrTypePrec + 1)(toText(tp2)))
            case MatchType(bound, scrutinee, cases):
                changePrec(GlobalPrec):
                    def caseText(tp: Type): Text =
                        match tp:
                        case (tp: HKTypeLambda): caseText(tp.resultType)
                        case defn.MatchCase(pat, body): "case " ~ toText(pat) ~ " => " ~ toText(body)
                        case _: "case " ~ toText(tp)

                    def casesText = Text(cases.map(caseText), "\n")
                    atPrec(InfixPrec)(toText(scrutinee)) ~ keywordStr(" match ") ~ "{" ~ casesText ~ "}" ~ (" <: " ~ toText(bound) `provided` (not bound.isAny))
                .close
            case CapturingType(parent, refs) as tp:
                val boxText: Text = Str("box ") `provided` (tp.isBoxed and ccVerbose)
                if elideCapabilityCaps and parent.derivesFromCapability and refs.containsGlobalOrLocalCap and (not parent.derivesFromStateful or refs.isReadOnly):
                    toText(parent)
                else: toTextCapturing(parent, refs, boxText)
            case (tp: PreviousErrorType) if ctx.settings.XprintTypes.value: "<error>"  # do not print previously reported error message because they may try to print this error type again recursively
            case (tp: ErrorType): s"<error {tp.msg.message}>"
            case (tp: WildcardType): if (tp.optBounds.exists): "<?" ~ toTextRHS(tp.bounds) ~ ">" else: "<?>"
            case NoType: "<notype>"
            case NoPrefix: "<noprefix>"
            case (tp: MethodType):
                changePrec(GlobalPrec):
                    "(" ~ keywordText("using ").provided(tp.isContextualMethod) ~ keywordText("implicit ").provided(tp.isImplicitMethod and not tp.isContextualMethod) ~ paramsText(tp) ~ ")" ~ (Str(": ") `provided` (not tp.resultType.isInstanceOf[MethodOrPoly])) ~ CCState.inNewExistentialScope(tp)(toText(tp.resultType))
            case ExprType(restp):
                def arrowText: Text =
                    match restp:
                    case AnnotatedType(parent, ann: RetainingAnnotation) if not ann.isStrict:
                        match ann.retainedType.retainedElementsRaw:
                        case ref :: Nil if ref.isCapsAnyRef: Str("=>")
                        case refs: Str("->") ~ toTextRetainedElems(refs)
                    case _: if Feature.pureFunsEnabled: "->" else: "=>"

                changePrec(GlobalPrec)(arrowText ~ " " ~ toText(restp))
            case (tp: HKTypeLambda):
                changePrec(GlobalPrec):
                    "[" ~ paramsText(tp) ~ "]" ~ hashStr(tp) ~ Str(" =>> ") ~ toTextGlobal(tp.resultType)
            case (tp: PolyType):
                changePrec(GlobalPrec):
                    "[" ~ paramsText(tp) ~ "]" ~ hashStr(tp) ~ (Str(": ") `provided` (not tp.resultType.isInstanceOf[MethodOrPoly])) ~ toTextGlobal(tp.resultType)
            case AnnotatedType(tpe, annot):
                match annot:
                case (annot: RetainingAnnotation):
                    if Feature.ccEnabledSomewhere:
                        toTextCapturing(tpe, annot.retainedType.retainedElementsRaw, "") ~ Str("R").provided(printDebug)
                    else: toText(tpe)
                case (annot: CaptureAnnotation):
                    val boxText: Text = Str("box ") `provided` (annot.boxed and ccVerbose)
                    toTextCapturing(tpe, annot.refs, boxText)
                case _ if defn.SilentAnnots.contains(annot.symbol) and not printDebug: toText(tpe)
                case _: toTextLocal(tpe) ~ " " ~ toText(annot)
            case (tp: TypeVar):
                def toTextCaret(tp: Type) = if printDebug: toTextLocal(tp) ~ Str("^") else: toText(tp)
                if (tp.isInstantiated): toTextCaret(tp.instanceOpt)
                else:
                    constr = ctx.typerState.constraint

                    bounds =
                        if constr.contains(tp): withMode(Mode.Printing)(TypeComparer.fullBounds(tp.origin))
                        else: TypeBounds.empty

                    if (bounds.isTypeAlias): toTextCaret(bounds.lo)
                    else if (ctx.settings.YshowVarBounds.value): "(" ~ toText(tp.origin) ~ "?" ~ toText(bounds) ~ ")"
                    else: toText(tp.origin)
            case (tp: LazyRef):
                def refTxt =
                    try: toTextGlobal(tp.ref)
                    except Exception: Str("...")
                # reconsider catching errors

                "LazyRef(" ~ refTxt ~ ")"
            case Range(lo, hi): toText(lo) ~ ".." ~ toText(hi)
            case _: tp.fallbackToText(self)
        .close

    open def toTextSingleton(tp: SingletonType): Text =
        saved = elideCapabilityCaps
        elideCapabilityCaps := not ccVerbose and not ctx.settings.explain.value
        # don't elide capability capture sets under -Ycc-verbose or -explain
        try: "(" ~ toTextRef(tp) ~ " : " ~ toTextGlobal(tp.underlying) ~ ")"
        finally: elideCapabilityCaps := saved

    #[protected]# open def specialAnnotText(sym: ClassSymbol, tp: Type): Text =
        """ Print the annotation that are meant to be on the parameter symbol but was moved
           to parameter types. Examples are `@use` and `@consume`.
        """
        Str(s"@{sym.name} ").provided(tp.hasAnnotation(sym))

    open def paramsText(lam: LambdaType): Text =
        def paramText(ref: ParamRef) =
            erased = ref.underlying.hasAnnotation(defn.ErasedParamAnnot)
            keywordText("erased ").provided(erased) ~ specialAnnotText(defn.ConsumeAnnot, ref.underlying) ~ ParamRefNameString(ref) ~ hashStr(lam) ~ toTextRHS(ref.underlying, isParameter = True)

        Text(lam.paramRefs.map(paramText), ", ")

    #[protected]# open def ParamRefNameString(name: Name): String = nameString(name)

    #[protected]# open def ParamRefNameString(param: ParamRef): String =
        ParamRefNameString(param.binder.paramNames(param.paramNum))

    #[protected]# open def simpleNameString(sym: Symbol): String = nameString(sym.name)
    """ The name of the symbol without a unique id."""

    #[protected]# open def hashStr(tp: Type): String =
        """ If -uniqid is set, the hashcode of the type, after a #"""
        if showUniqueIds: "#" + tp.hashCode else: ""

    #[protected]# open def idString(sym: Symbol): String =
        """ A string to append to a symbol composed of:
            - if -uniqid is set, its unique id after a #.
            - if -Yprint-level, its nesting level after a %.
        """
        (if (showUniqueIds or Printer.debugPrintUnique): "#" + sym.id else: "") + (if showNestingLevel: "%" + sym.nestingLevel else: "")

    open def nameString(sym: Symbol): String = simpleNameString(sym) + idString(sym)  # + "<" + (if (sym.exists) sym.owner else "") + ">"

    open def fullNameString(sym: Symbol): String =
        if (sym `eq` defn.FromJavaObjectSymbol) and not printDebug: fullNameString(defn.ObjectClass)
        else if sym.isRoot or sym == NoSymbol or sym.owner.isEffectiveRoot: nameString(sym)
        else: fullNameString(fullNameOwner(sym)) + "." + nameString(sym)

    #[protected]# open def fullNameOwner(sym: Symbol): Symbol = sym.effectiveOwner.enclosingClass
    #[protected]# open def objectPrefix: String = "object "
    #[protected]# open def packagePrefix: String = "package "

    #[protected]# open def trimPrefix(text: Text): Text =
        text.stripPrefix(objectPrefix).stripPrefix(packagePrefix)

    #[protected]# open def selectionString(tp: NamedType): String =
        sym = if (homogenizedView): tp.symbol else: tp.currentSymbol
        if (sym.exists): nameString(sym) else: nameString(tp.name)

    open def toTextRef(tp: SingletonType): Text =
        """ The string representation of this type used as a prefix"""
        controlled:
            match tp:
            case (tp: TermRef): toTextPrefixOf(tp) ~ selectionString(tp)
            case (tp: ThisType): nameString(tp.cls) + ".this"
            case SuperType(thistpe: SingletonType, _): toTextRef(thistpe).map(_.replaceAll("\\bthis$", "super"))
            case SuperType(thistpe, _): "Super(" ~ toTextGlobal(thistpe) ~ ")"
            case ConstantType(value) as tp: toText(value)
            case (pref: TermParamRef): ParamRefNameString(pref) ~ hashStr(pref.binder)
            case (tp: RecThis):
                idx = openRecs.reverse.indexOf(tp.binder)
                if (idx >= 0): selfRecName(idx + 1) else: "{...}.this"  # TODO move underlying type to an addendum, e.g. ... z3 ... where z3: ...
            case (tp: SkolemType):
                def reprStr = toText(tp.repr) ~ hashStr(tp)
                if homogenizedView: toText(tp.info)
                else if ctx.settings.XprintTypes.value: "<" ~ reprStr ~ ":" ~ toText(tp.info) ~ ">"
                else: reprStr

    open def toTextCapability(c: Capability): Text =
        match c:
        case ReadOnly(c1): toTextCapability(c1) ~ ".rd"
        case Classified(c1, only, _ as `except`):
            withOnly =
                if only == defn.AnyClass: toTextCapability(c1)
                else: toTextCapability(c1) ~ s".only[{nameString(only)}]"

            `except`.foldLeft(withOnly)((t, e) => t ~ s".except[{nameString(e)}]")
        case Maybe(c1): toTextCapability(c1) ~ "?"
        case GlobalAny: "any"
        case GlobalFresh: "fresh"
        case (c: ResultCap):
            def idStr = s"##{c.rootId}"
            # TODO: Better printing? USe a mode where we print more
            openExistentials = CCState.openExistentialScopes

            val vbleText: Text =
                match openExistentials.indexOf(c.binder):
                case -1 if openExistentials.nonEmpty:
                    # Use long output if we are printing a result of a function type, but the
                    # ResultCap does not prefer to a prefix in that type
                    "<fresh of " ~ toText(c.binder) ~ ">"
                case n: "outer_" * n + "fresh"

            vbleText ~ Str(idStr).provided(showUniqueIds) ~ Str(hashStr(c.binder)).provided(showUniqueIds | printDebug)
        case (c: LocalCap):
            idStr = if showUniqueIds: s"#{c.rootId}" else: ""

            def classified =
                if c.hiddenSet.classifier == defn.AnyClass: ""
                else: s" classified as {c.hiddenSet.classifier.name.show}"

            def prefixTxt: Text =
                match c.prefix:
                case NoPrefix: ""
                case (_: ThisType) if not ccVerbose: ""
                case (pre: TermRef) if not ccVerbose and pre.name == nme.SKOLEM: ""
                case (pre: SingletonType): toTextRef(pre) ~ "."
                case pre: toText(pre) ~ "."

            def core: Text =
                if ccVerbose:
                    s"<any{idStr} created in {c.ccOwnerStr}" ~ c.origin.explanation ~ " hiding " ~ toTextCaptureSet(c.hiddenSet) ~ classified ~ ">"
                else: "any"

            prefixTxt ~ core
        case (tp: TypeProxy):
            match homogenize(tp):
            case (tp: SingletonType): toTextRef(tp)
            case tp: toText(tp)

    #[protected]# open def isOmittablePrefix(sym: Symbol): Boolean =
        defn.unqualifiedOwnerTypes.exists(_.symbol == sym) or isEmptyPrefix(sym)

    open def toTextPrefixOf(tp: NamedType): Text =
        """ The string representation of type prefix, including separator"""
        controlled:
            match homogenize(tp.prefix):
            case NoPrefix: ""
            case (prefix: SingletonType): toTextRef(prefix) ~ "."
            case prefix:
                # Use "." for Java nested classes (e.g., java.util.Map.Entry)
                # Use "#" for Scala type projections (e.g., Outer#Inner)
                separator = if (isJavaNestedClass(tp)): "." else: "#"
                trimPrefix(toTextLocal(prefix)) ~ separator

    #[protected]# open def isEmptyPrefix(sym: Symbol): Boolean =
        sym.isEffectiveRoot or sym.isAnonymousClass or sym.name.isReplWrapperName

    #[protected]# open def isJavaNestedClass(tp: NamedType)(using Context): Boolean =
        """ Check if tp represents a Java nested class that should use "." separator."""
        sym = tp.symbol
        sym.exists and sym.`is`(JavaDefined) and sym.isClass and sym.owner.exists and sym.owner.`is`(JavaDefined)
        and sym.owner.isClass

    #[protected]# open def toTextRHS(optType: Option[Type]): Text =
        """ String representation of a definition's type following its name,
            if symbol is completed, ": ?" otherwise.
        """
        match optType:
        case Some(tp): toTextRHS(tp)
        case `None`: ": ?"

    #[protected]# open def decomposeLambdas(bounds: TypeBounds): (Text, TypeBounds) =
        def decompose(tp: Type): (Text, Type) =
            match tp.stripTypeVar:
            case (lam: HKTypeLambda):
                names =
                    if lam.isDeclaredVarianceLambda:
                        lam.paramNames.lazyZip(lam.declaredVariances).map((name, v) => varianceSign(v) + name)
                    else: lam.paramNames.map(_.toString)

                infos = lam.paramInfos.map(toText)
                tparams = names.zip(infos).map(_ ~ _)
                ("[" ~ Text(tparams, ",") ~ "]", lam.resType)
            case _: ("", tp)

        match bounds:
        case (bounds: AliasingBounds):
            val (tparamStr, aliasRhs) = decompose(bounds.alias)
            (tparamStr, bounds.derivedAlias(aliasRhs))
        case TypeBounds(lo, hi):
            val (_, loRhs) = decompose(lo)
            val (tparamStr, hiRhs) = decompose(hi)
            (tparamStr, bounds.derivedTypeBounds(loRhs, hiRhs))
    end decomposeLambdas

    private def isCaptureVarBounds(lo: Type, hi: Type): Boolean =
        """ Is this a capture variable's bounds? i.e. lo and hi are both CapSet-based."""
        lo.derivesFromCapSet and:
            match hi:
            case CapturingType(parent, _): parent.derivesFromCapSet
            case hi: hi.derivesFromCapSet

    private def toTextCaptureVarBounds(lo: Type, hi: Type): Text =
        """ Print capture variable bounds using `^` syntax.
            Plain CapSet lower bound, empty lower bound, and universal upper bound are elided.
        """
        loText =
            match lo:
            case CapturingType(_, refs: CaptureSet) if refs.elems.isEmpty and not ccVerbose: Text()  # empty lower bound
            case CapturingType(_, refs): " >: " ~ toTextCaptureSet(refs)
            case _: Text()  # plain CapSet = trivial lower bound

        hiText =
            match hi:
            case CapturingType(_, refs) if isElidableUniversal(refs): Text()  # trivial upper bound
            case CapturingType(_, refs): " <: " ~ toTextCaptureSet(refs)
            case _: Text()

        Str("^") ~ loText ~ hiText

    #[protected]# open def toTextRHS(tp: Type, isParameter: Boolean = False): Text =
        """ String representation of a definition's type following its name"""
        controlled:
            match homogenize(tp):
            case (tp: TypeBounds):
                val (tparamStr, rhs) = decomposeLambdas(tp)

                binder =
                    match rhs:
                    case (tp: AliasingBounds): " = " ~ toText(tp.alias)
                    case TypeBounds(lo, hi) if not printDebug and Feature.ccEnabledSomewhere and isCaptureVarBounds(lo, hi):
                        toTextCaptureVarBounds(lo, hi)
                    case TypeBounds(lo, hi):
                        (if lo.isExactlyNothing: Text() else: " >: " ~ toText(lo)) ~ (if hi.isExactlyAny or (not printDebug and hi.isFromJavaObject): Text() else: " <: " ~ toText(hi))

                tparamStr ~ binder
            case ClassInfo(pre, cls, cparents, decls, selfInfo) as tp:
                preText = toTextLocal(pre)
                val (tparams, otherDecls) = decls.toList `partition` treatAsTypeParam
                tparamsText = if (tparams.isEmpty): Text() else: ("[" ~ dclsText(tparams) ~ "]").close

                val selfText: Text =
                    match selfInfo:
                    case NoType: Text()
                    case (sym: Symbol) if not sym.isCompleted: "this: ? =>"
                    case _: "this: " ~ atPrec(InfixPrec)(toText(tp.selfType)) ~ " =>"

                trueDecls = otherDecls.filterNot(treatAsTypeArg)

                declsText =
                    if (trueDecls.isEmpty or not ctx.settings.Ydebug.value): Text() else: dclsText(trueDecls)

                tparamsText ~ " extends " ~ toTextParents(tp.parents) ~~ "{" ~ selfText ~ declsText ~ "} at " ~ preText
            case (mt: MethodType): toTextGlobal(mt)
            case (tp: ExprType):
                # parameterless methods require special treatment, see #11201
                (if (isParameter): ": => " else: ": ") ~ toTextGlobal(tp.widenExpr)
            case (tp: PolyType):
                "[" ~ paramsText(tp) ~ "]" ~ (Str(": ") `provided` (not tp.resultType.isInstanceOf[MethodOrPoly])) ~ toTextGlobal(tp.resultType)
            case tp: ": " ~ toTextGlobal(tp)

    #[protected]# open def toTextParents(parents: List[Type]): Text =
        Text(parents.map(toTextLocal), " with ")

    #[protected]# open def treatAsTypeParam(sym: Symbol): Boolean = False
    #[protected]# open def treatAsTypeArg(sym: Symbol): Boolean = False
    #[protected]# open def moduleStr(sym: Symbol): String = if sym.isMagic: "module" else: "object"

    open def kindString(sym: Symbol): String =
        """ String representation of symbol's kind."""
        flags = sym.flagsUNSAFE
        if (flags.`is`(PackageClass)): "package class"
        else if (flags.`is`(PackageVal)): "package"
        else if (sym.isPackageObject):
            if (sym.isClass): s"package {moduleStr(sym)} class" else: s"package {moduleStr(sym)}"
        else if (sym.isAnonymousClass): "anonymous class"
        else if (flags.`is`(ModuleClass)): s"{moduleStr(sym)} class"
        else if (flags.`is`(ModuleVal)): "object"
        else if (flags.`is`(Trait)): "trait"
        else if (sym.isClass): "class"
        else if (sym.isType): "type"
        else if (sym.isGetter): "getter"
        else if (sym.isSetter): "setter"
        else if sym.`is`(Param): "parameter"
        else if sym.`is`(Given): "given instance"
        else if (flags.`is`(Lazy)): "lazy value"
        else if (sym.isMutableVar): "variable"
        else if (sym.isClassConstructor and sym.isPrimaryConstructor and not sym.isMagic):
            "primary constructor"
        else if (sym.isClassConstructor): "constructor"
        else if (sym.`is`(Method)): "method"
        else if (sym.isTerm): "value"
        else: ""

    #[protected]# open def keyString(sym: Symbol): String =
        """ String representation of symbol's definition keyword"""
        flags = sym.flagsUNSAFE
        if (flags.isAllOf(JavaInterface)): "interface"
        else if (flags.`is`(Trait)): "trait"
        else if (flags.`is`(Module)): "object"
        else if (sym.isClass): "class"
        else if (sym.isType): "type"
        else if (sym.isMutableVarOrAccessor): "var"
        else if (flags.`is`(Package)): "package"
        else if (sym.`is`(Method)): "def"
        else if (sym.isTerm and not flags.`is`(Param)): "val"
        else: ""

    #[protected]# open def privateWithinString(sym: Symbol): String =
        if (sym.exists and sym.privateWithin.exists):
            nameString(sym.privateWithin.name.stripModuleClassSuffix)
        else: ""

    #[protected]# open def toTextFlags(sym: Symbol): Text = toTextFlags(sym, sym.flagsUNSAFE)
    """ String representation of symbol's flags"""

    #[protected]# open def toTextFlags(sym: Symbol, flags: FlagSet): Text =
        Text(flags.flagStrings(privateWithinString(sym)).map(flag => stringToText(keywordStr(flag))), " ")

    open def annotsText(sym: Symbol): Text = Text(sym.annotations.map(toText))
    open def dclText(sym: Symbol): Text = dclTextWithInfo(sym, sym.unforcedInfo)
    open def dclText(d: SingleDenotation): Text = dclTextWithInfo(d.symbol, Some(d.info))

    private def dclTextWithInfo(sym: Symbol, info: Option[Type]): Text =
        (toTextFlags(sym) ~~ keyString(sym) ~~ (varianceSign(sym.variance) ~ nameString(sym)) ~ toTextRHS(info)).close

    open def toText(sym: Symbol): Text =
        local:
            kindString(sym) ~~ local:
                if (sym.isAnonymousClass): toTextParents(sym.info.parents) ~~ "{...}"
                else if (hasMeaninglessName(sym) and not printDebug): simpleNameString(sym.owner) + idString(sym)
                else if sym.`is`(Package): fullNameString(sym)
                else: nameString(sym)
        .close

    open def locationText(sym: Symbol): Text =
        if not sym.exists: ""
        else:
            ownr = sym.effectiveOwner
            if ownr.isClass and not isEmptyPrefix(ownr): " in " ~ toText(ownr) else: Text()

    open def locatedText(sym: Symbol): Text = (toText(sym) ~ locationText(sym)).close

    open def extendedLocationText(sym: Symbol): Text =
        if (not sym.exists): ""
        else if isEmptyPrefix(sym.owner): " in the empty package"
        else:
            def recur(ownr: Symbol, innerLocation: String): Text =
                def nextOuter(innerKind: String): Text =
                    recur(
                        ownr.effectiveOwner,
                        if (not innerLocation.isEmpty): innerLocation else: s" in an anonymous {innerKind}"
                    )

                def showLocation(ownr: Symbol, where: String): Text =
                    innerLocation ~ " " ~ where ~ " " ~ toText(ownr)

                if (ownr.isAnonymousClass): nextOuter("class")
                else if (ownr.isAnonymousFunction): nextOuter("function")
                else if (isEmptyPrefix(ownr)): ""
                else if (ownr.isLocalDummy): showLocation(ownr.owner, "locally defined in")
                else if (ownr.isTerm and not ownr.isOneOf(Module | Method)):
                    showLocation(ownr, "in the initializer of")
                else: showLocation(ownr, "in")

            recur(sym.owner, "")

    open def toText(denot: Denotation): Text = toText(denot.symbol) ~ "/D"

    open def toText(const: Constant): Text =
        match const.tag:
        case StringTag: literalText(Chars.escapedString(const.value.toString, quoted = True))
        case ClazzTag: "classOf[" ~ toText(const.typeValue) ~ "]"
        case CharTag: literalText(Chars.escapedChar(const.charValue))
        case LongTag: literalText(const.longValue.toString + "L")
        case DoubleTag: literalText(const.doubleValue.toString + "d")
        case FloatTag: literalText(const.floatValue.toString + "f")
        case _: literalText(String.valueOf(const.value))

    override open def annotText(annot: Annotation): Text = annotText(annot.symbol)
    """ Usual target for `Annotation#toText`, overridden in RefinedPrinter, which also
        looks at trees.
    """

    #[protected]# open def annotText(sym: Symbol): Text = s"@{sym.name}"
    open def toText(annot: Annotation): Text = annot.toText(self)

    open def toText(param: LambdaParam): Text =
        varianceSign(param.paramVariance) ~ toText(param.paramName) ~ (if param.isTypeParam: "" else: ": ") ~ toText(param.paramInfo)

    #[protected]# def escapedString(str: String): String = Chars.escapedString(str, quoted = False)
    open def dclsText(syms: List[Symbol], sep: String): Text = Text(syms `map` dclText, sep)
    open def toText(sc: Scope): Text = ("Scope{" ~ dclsText(sc.toList) ~ "}").close

    open def toText[T <: Untyped](tree: Tree[T]): Text =
        local:
            def toTextElem(elem: Any): Text =
                match elem:
                case (elem: Showable): elem.toText(self)
                case (elem: List[_]): "List(" ~ Text(elem `map` toTextElem, ",") ~ ")"
                case elem: elem.toString

            nodeName = tree.productPrefix
            elems = Text(tree.productIterator.map(toTextElem).toList, ", ")

            tpSuffix =
                if (ctx.settings.XprintTypes.value and tree.hasType): " | " ~ toText(tree.typeOpt) else: Text()

            nodeName ~ "(" ~ elems ~ tpSuffix ~ ")" ~ Str(tree.sourcePos.toString).provided(printDebug)
        .close

    open def toText(pos: SourcePosition): Text =
        if (not pos.exists): "<no position>"
        else if (pos.source.exists): s"{pos.source.name}:{pos.line + 1}"
        else: s"(no source file, offset = {pos.span.point})"

    open def toText(cand: Candidate): Text =
        "Cand(" ~ toTextRef(cand.ref) ~ (if cand.isConversion: " conv" else: "") ~ (if cand.isExtension: " ext" else: "") ~ Str(" L" + cand.level) ~ ")"

    open def toText(result: SearchResult): Text =
        match result:
        case (result: SearchSuccess): "SearchSuccess: " ~ toText(result.ref) ~ " via " ~ toText(result.tree)
        case (result: SearchFailure):
            match result.reason:
            case (_: NoMatchingImplicits): "No Matching Implicit"
            case (_: DivergingImplicit): "Diverging Implicit"
            case (result: AmbiguousImplicits):
                "Ambiguous Implicit: " ~ toText(result.alt1.ref) ~ " and " ~ toText(result.alt2.ref)
            case _: "Search Failure: " ~ toText(result.tree)

    open def toText(importInfo: ImportInfo): Text =
        siteStr = importInfo.site.show
        exprStr = if siteStr.endsWith(".type"): siteStr.dropRight(5) else: siteStr

        selectorStr =
            match importInfo.selectors:
            case sel :: Nil if sel.renamed.isEmpty and sel.bound.isEmpty:
                if sel.isGiven: "given" else: sel.name.show
            case _: if ctx.compilationUnit.isMagic: "..." else: "{...}"

        if ctx.compilationUnit.isMagic: s"from {exprStr} import ..." else: s"import {exprStr}.{selectorStr}"

    open def toText(c: OrderingConstraint): Text =
        savedConstraint = ctx.typerState.constraint
        try:
            # The current TyperState constraint determines how type variables are printed
            ctx.typerState.constraint := c

            def entryText(tp: Type) =
                match tp:
                case (tp: TypeBounds): toText(tp)
                case _: " := " ~ toText(tp)

            indent = 3
            uninstVarsText = " uninstantiated variables: " ~ Text(c.uninstVars.map(toText), ", ")
            constrainedText = " constrained types: " ~ Text(c.domainLambdas.map(toText), ", ")

            boundsText =
                " bounds: " ~ local:
                    assocs = [(" " * indent) ~ toText(param) ~ entryText(c.entry(param)) for param in c.domainParams]
                    Text(assocs, "\n")

            orderingText =
                " ordering: " ~ local:
                    deps =
                        [(" " * indent) ~ toText(param) ~ " <: " ~ Text(ups.map(toText), ", ") for param in c.domainParams for ups = c.minUpper(param) if ups.nonEmpty]

                    Text(deps, "\n")

            depsText = if Config.showConstraintDeps: c.depsToString else: ""
            #Printer.debugPrintUnique = false
            Text.lines(List(uninstVarsText, constrainedText, boundsText, orderingText, depsText))
        finally: ctx.typerState.constraint := savedConstraint

    open def toText(g: GadtConstraint): Text =
        deps =
            g.symbols.traverse: sym =>
                yield:
                    bound = g.fullBounds(sym).nn
                    (typeText(toText(sym.typeRef)) ~ toText(bound)).close

        ("GadtConstraint(" ~ Text(deps, ", ") ~ ")").close

    open def plain: PlainPrinter = self

    #[protected]# open def keywordStr(text: String): String =
        coloredStr(text, SyntaxHighlighting.KeywordColor)

    #[protected]# open def keywordText(text: String): Text =
        coloredStr(text, SyntaxHighlighting.KeywordColor)

    #[protected]# open def valDefText(text: Text): Text =
        coloredText(text, SyntaxHighlighting.DefinitionColor)

    #[protected]# open def typeText(text: Text): Text = coloredText(text, SyntaxHighlighting.TypeColor)

    #[protected]# open def literalText(text: Text): Text =
        coloredText(text, SyntaxHighlighting.LiteralColor)

    #[protected]# open def coloredStr(text: String, color: String): String =
        if (ctx.useColors): color + text + SyntaxHighlighting.NoColor else: text

    #[protected]# open def coloredText(text: Text, color: String): Text =
        if (ctx.useColors): color ~ text ~ SyntaxHighlighting.NoColor else: text
