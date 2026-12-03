# package dotty.tools.dotc.semanticdb
from .Access import PrivateAccess, PrivateThisAccess, PrivateWithinAccess, ProtectedAccess, ProtectedThisAccess, ProtectedWithinAccess, PublicAccess
from .Signature import MethodSignature, TypeSignature, ValueSignature
from .dotty.tools.dotc import core
from .core.Symbols import Symbol, defn, NoSymbol
from .core.Contexts import *
from .core import Names
from .core.Names import Name
from .core.Types import Type, TypeBounds
from .core.Flags import *
from .core.Flags import Synthetic
from .core import NameKinds
from .core.StdNames import nme
from .SymbolInformation import Kind as k
from .dotty.tools.dotc.util import SourceFile
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.dotc.core.Names import Designator
from java.lang.Character import isJavaIdentifierPart, isJavaIdentifierStart
from scala.annotation.internal import sharable
from scala.annotation import switch

private[semanticdb] object Scala3:
    from .Symbols import *
    from .core.NameOps import *
    @sharable private val unicodeEscape = r"\$u(\p{{XDigit}}{{4}})".r
    @sharable private val locals = r"local(\d+)".r
    @sharable private val ctor = r"[^;].*`<init>`\((?:\+\d+)?\)\.".r
    private val WILDCARDTypeName = nme.WILDCARD.toTypeName

    def range(span: Span, treeSource: SourceFile): Option[Range] =
        def lineCol(offset: Int) = (treeSource.offsetToLine(offset), treeSource.column(offset))
        val (startLine, startCol) = lineCol(span.start)
        val (endLine, endCol) = lineCol(span.end)
        Some(Range(startLine, startCol, endLine, endCol))

    def namePresentInSource(desig: Designator, span: Span, source: SourceFile)(using Context): Boolean =
        if not span.exists: False
        else:
            content = source.textContent()

            nameInSource =
                if content.lift(span.end - 1).contains(c'`'):
                    if span.start + 1 < span.end - 1: content.substring(span.start + 1, span.end - 1) else: ""
                else if span.end <= content.length: content.substring(span.start, span.end)
                else: ""
            # span.end > content.length happens in, e.g., tests/pos/i23897.scala

            # for secondary constructors `this`
            match desig:
            case (sym: Symbol):
                if sym.isConstructor and (sym.isPrimaryConstructor or nameInSource == nme.THISkw.toString): True
                else:
                    target = if sym.isPackageObject: sym.owner else: sym
                    nameInSource == target.name.stripModuleClassSuffix.lastPart.toString
            case (name: Name):
                # println(nameInSource)
                # println(name.mangledString)
                nameInSource == name.mangledString

    sealed trait FakeSymbol:
        private[Scala3] var sname: Option[String] := `None`

    case class WildcardTypeSymbol(owner: Symbol, bounds: TypeBounds) extends FakeSymbol
    """ Fake symbol that represents wildcard symbol which will be converted to
       semanticdb symbol with
       - name: local...
       - SymbolInformation with signature TypeSignature of given type bound.
    """

    case class TermParamRefSymbol(owner: Symbol, name: Name, tp: Type) extends FakeSymbol
    case class TypeParamRefSymbol(owner: Symbol, name: Name, tp: TypeBounds) extends FakeSymbol
    case class RefinementSymbol(owner: Symbol, name: Name, tp: Type) extends FakeSymbol
    type SemanticSymbol = Symbol | FakeSymbol

    witness object SemanticSymbolOps extends AnyRef:
        extension (sym: SemanticSymbol):
            def name(using Context): Name =
                match sym:
                case (s: Symbol): s.name
                case (s: WildcardTypeSymbol): nme.WILDCARD
                case (s: TermParamRefSymbol): s.name
                case (s: TypeParamRefSymbol): s.name
                case (s: RefinementSymbol): s.name

            def symbolName(using builder: SemanticSymbolBuilder)(using Context): String =
                match sym:
                case (s: Symbol): builder.symbolName(s)
                case (s: FakeSymbol):
                    s.sname.getOrElse:
                        sname = builder.symbolName(s)
                        s.sname := Some(sname)
                        sname

            def symbolInfo(symkinds: Set[SymbolKind])(using LinkMode, TypeOps, SemanticSymbolBuilder, Context): SymbolInformation =
                match sym:
                case (s: Symbol):
                    kind = s.symbolKind(symkinds)
                    sname = sym.symbolName
                    signature = s.info.toSemanticSig(s)

                    symbolAnnotations =
                        s.annotations.collect:
                            case annot if annot.symbol != defn.BodyAnnot and annot.symbol != defn.ChildAnnot:
                                Annotation(annot.tree.tpe.toSemanticType(annot.symbol))

                    SymbolInformation(
                        symbol = sname,
                        language = Language.SCALA,
                        kind = kind,
                        properties = s.symbolProps(symkinds),
                        displayName = Symbols.displaySymbol(s),
                        signature = signature,
                        access = s.symbolAccess(kind),
                        overriddenSymbols = s.overriddenSymbols,
                        annotations = symbolAnnotations
                    )
                case (s: WildcardTypeSymbol):
                    SymbolInformation(
                        symbol = symbolName,
                        language = Language.SCALA,
                        kind = SymbolInformation.Kind.TYPE,
                        displayName = nme.WILDCARD.show,
                        signature = s.bounds.toSemanticSig(s.owner)
                    )
                case (s: TermParamRefSymbol):
                    SymbolInformation(
                        symbol = symbolName,
                        language = Language.SCALA,
                        kind = SymbolInformation.Kind.PARAMETER,
                        displayName = s.name.show.unescapeUnicode,
                        signature = s.tp.toSemanticSig(s.owner)
                    )
                case (s: TypeParamRefSymbol):
                    SymbolInformation(
                        symbol = symbolName,
                        language = Language.SCALA,
                        kind = SymbolInformation.Kind.TYPE_PARAMETER,
                        displayName = s.name.show.unescapeUnicode,
                        signature = s.tp.toSemanticSig(s.owner)
                    )
                case (s: RefinementSymbol):
                    signature = s.tp.toSemanticSig(s.owner)

                    kind =
                        match signature:
                        case (_: TypeSignature): SymbolInformation.Kind.TYPE
                        case (_: MethodSignature): SymbolInformation.Kind.METHOD
                        case (_: ValueSignature): SymbolInformation.Kind.FIELD
                        case _: SymbolInformation.Kind.UNKNOWN_KIND

                    SymbolInformation(
                        symbol = symbolName,
                        language = Language.SCALA,
                        kind = kind,
                        displayName = s.name.show.unescapeUnicode,
                        properties = SymbolInformation.Property.ABSTRACT.value,
                        signature = signature
                    )
    end SemanticSymbolOps

    enum SymbolKind:
        derive CanEqual
        private val kind: {self} = self
        case Val, Var, Setter, Abstract, TypeVal

        def isVar: Boolean =
            match kind:
            case Var | Setter: True
            case _: False

        def isVal: Boolean = kind == Val
        def isTypeVal: Boolean = kind == TypeVal
        def isVarOrVal: Boolean = kind.isVar or kind.isVal
    end SymbolKind

    object SymbolKind:
        val ValSet = Set(Val)
        val VarSet = Set(Var)
        val emptySet = Set.empty[SymbolKind]
    end SymbolKind

    object Symbols:
        val RootPackage: String = "_root_/"
        val EmptyPackage: String = "_empty_/"
        val LocalPrefix: String = "local"
        val PackageObjectDescriptor: String = "package."
        val s"{_ as RootPackageName}/" = (RootPackage: @unchecked)
        val s"{_ as EmptyPackageName}/" = (EmptyPackage: @unchecked)

        def displaySymbol(symbol: Symbol)(using Context): String =
            if symbol.isPackageObject: displaySymbol(symbol.owner)
            else if symbol.`is`(ModuleClass): displaySymbol(symbol.sourceModule)
            else if symbol == defn.RootPackage: RootPackageName
            else if symbol.isEmptyPackage: EmptyPackageName
            else: symbol.name.show
    end Symbols

    witness object NameOps extends AnyRef:
        extension (name: Name):
            def isWildcard =
                match name:
                case nme.WILDCARD | WILDCARDTypeName: True
                case _: name.`is`(NameKinds.WildcardParamName)

            def isScala2PackageObjectName: Boolean =
                match name:
                case (name: Names.TermName): name == nme.PACKAGE
                case (name: Names.TypeName):
                    match name.toTermName:
                    case NameKinds.ModuleClassName(original): original.isScala2PackageObjectName
                    case _: False

            def isEmptyNumbered: Boolean =
                not name.`is`(NameKinds.WildcardParamName) and not name.`is`(NameKinds.ContextBoundParamName) and not name.`is`(NameKinds.ContextFunctionParamName) and:
                    match name:
                    case NameKinds.AnyNumberedName(nme.EMPTY, _): True
                    case _: False

            def isDynamic(using Context): Boolean =
                name == nme.applyDynamic or name == nme.selectDynamic or name == nme.updateDynamic
                or name == nme.applyDynamicNamed
    end NameOps

    witness object SymbolOps extends AnyRef:
        extension (sym: Symbol):
            def ifExists(using Context): Option[Symbol] = if sym.exists: Some(sym) else: `None`

            def isScala2PackageObject(using Context): Boolean =
                sym.name.isScala2PackageObjectName and sym.owner.`is`(Package) and sym.`is`(Module)

            def isAnonymous(using Context): Boolean =
                sym.isAnonymousClass or sym.isAnonymousModuleVal or sym.isAnonymousFunction

            def matchingSetter(using Context): Symbol =
                setterName = sym.name.toTermName.setterName

                extension (t: Type):
                    inline def matchingType =
                        match t.paramInfoss:
                        case (arg :: Nil) :: Nil: t.resultType == defn.UnitType and arg == sym.info
                        case _: False

                sym.owner.info.decls.find(s => s.name == setterName and s.info.matchingType)

            #packages are always global

            # Non-self parameters for global symbols

            # Topelevel class symbols are global

            # Needed for refinement symbols, which are accessible in global scope
            def isGlobal(using Context): Boolean =
                """ Is symbol global? Non-global symbols get localN names"""
                sym.exists
                and (sym.`is`(Package) or not sym.isSelfSym and (sym.`is`(Param) and sym.owner.isGlobal or sym.owner.isClass or sym.owner.isType and not sym.owner.info.hiBound.isMatch) and sym.owner.isGlobal)

            def isLocalWithinSameName(using Context): Boolean =
                sym.exists and not sym.isGlobal and sym.name == sym.owner.name

            def isSyntheticWithIdent(using Context): Boolean =
                """ Synthetic symbols that are not anonymous or numbered empty ident"""
                sym.`is`(Synthetic) and not sym.isAnonymous and not sym.name.isEmptyNumbered

            def symbolName(using builder: SemanticSymbolBuilder)(using Context): String =
                """ The semanticdb name of the given symbol"""
                builder.symbolName(sym)

            def funParamSymbol(using builder: SemanticSymbolBuilder)(using Context): Name => Option[String] =
                builder.funParamSymbol(sym)

            def symbolKind(symkinds: Set[SymbolKind])(using Context): SymbolInformation.Kind =
                if sym.isTypeParam: SymbolInformation.Kind.TYPE_PARAMETER
                else if sym.`is`(TermParam): SymbolInformation.Kind.PARAMETER
                else if sym.isTerm and sym.owner.isTerm: SymbolInformation.Kind.LOCAL
                else if sym.isInlineMethod or sym.`is`(Macro): SymbolInformation.Kind.MACRO
                else if sym.isConstructor: SymbolInformation.Kind.CONSTRUCTOR
                else if sym.isSelfSym: SymbolInformation.Kind.SELF_PARAMETER
                else if sym.isOneOf(Method) or symkinds.exists(_.isVarOrVal): SymbolInformation.Kind.METHOD
                else if sym.isPackageObject: SymbolInformation.Kind.PACKAGE_OBJECT
                else if sym.`is`(Module): SymbolInformation.Kind.OBJECT
                else if sym.`is`(Package): SymbolInformation.Kind.PACKAGE
                else if sym.isAllOf(JavaInterface): SymbolInformation.Kind.INTERFACE
                else if sym.`is`(Trait): SymbolInformation.Kind.TRAIT
                else if sym.isClass: SymbolInformation.Kind.CLASS
                else if sym.isType: SymbolInformation.Kind.TYPE
                else if sym.`is`(ParamAccessor): SymbolInformation.Kind.FIELD
                else: SymbolInformation.Kind.UNKNOWN_KIND

            def symbolProps(symkinds: Set[SymbolKind])(using Context): Int =
                if sym.`is`(ModuleClass): return sym.sourceModule.symbolProps(symkinds)
                var props := 0
                if sym.isPrimaryConstructor: props |= SymbolInformation.Property.PRIMARY.value
                if sym.`is`(Abstract) or symkinds.contains(SymbolKind.Abstract):
                    props |= SymbolInformation.Property.ABSTRACT.value
                if sym.`is`(Final): props |= SymbolInformation.Property.FINAL.value
                if sym.`is`(Sealed): props |= SymbolInformation.Property.SEALED.value
                if sym.isOneOf(GivenOrImplicit): props |= SymbolInformation.Property.IMPLICIT.value
                if sym.`is`(Lazy, butNot = Module): props |= SymbolInformation.Property.LAZY.value
                if sym.isAllOf(Case | Module) or (sym.`is`(CaseClass) and not symkinds.exists(_.isTypeVal)) or #[ `t` of `case List[t] =>` (which has `CaseClass` flag) shouldn't be `CASE` ]# sym.isAllOf(EnumCase):
                    props |= SymbolInformation.Property.CASE.value
                if sym.`is`(Covariant): props |= SymbolInformation.Property.COVARIANT.value
                if sym.`is`(Contravariant): props |= SymbolInformation.Property.CONTRAVARIANT.value
                if sym.isAllOf(DefaultMethod | JavaDefined) or sym.`is`(Accessor) and sym.name.`is`(NameKinds.DefaultGetterName):
                    props |= SymbolInformation.Property.DEFAULT.value
                if symkinds.exists(_.isVal): props |= SymbolInformation.Property.VAL.value
                if symkinds.exists(_.isVar): props |= SymbolInformation.Property.VAR.value
                if sym.`is`(JavaStatic): props |= SymbolInformation.Property.STATIC.value
                if sym.`is`(Enum): props |= SymbolInformation.Property.ENUM.value
                if sym.`is`(Given): props |= SymbolInformation.Property.GIVEN.value
                if sym.`is`(Inline): props |= SymbolInformation.Property.INLINE.value
                if sym.`is`(Open): props |= SymbolInformation.Property.OPEN.value
                if sym.`is`(Open): props |= SymbolInformation.Property.OPEN.value
                if sym.`is`(Transparent): props |= SymbolInformation.Property.TRANSPARENT.value
                if sym.`is`(Infix): props |= SymbolInformation.Property.INFIX.value
                if sym.`is`(Opaque): props |= SymbolInformation.Property.OPAQUE.value
                props

            def symbolAccess(kind: SymbolInformation.Kind)(using Context, SemanticSymbolBuilder): Access =
                match kind:
                case k.LOCAL | k.PARAMETER | k.SELF_PARAMETER | k.TYPE_PARAMETER | k.PACKAGE | k.PACKAGE_OBJECT:
                    Access.Empty
                case _:
                    if (sym.privateWithin == NoSymbol):
                        if (sym.isAllOf(PrivateLocal)): PrivateThisAccess()
                        else if (sym.`is`(Private)): PrivateAccess()
                        else if (sym.isAllOf(ProtectedLocal)): ProtectedThisAccess()
                        else if (sym.`is`(Protected)): ProtectedAccess()
                        else: PublicAccess()
                    else:
                        ssym = sym.privateWithin.symbolName
                        if (sym.`is`(Protected)): ProtectedWithinAccess(ssym) else: PrivateWithinAccess(ssym)

            def overriddenSymbols(using Context, SemanticSymbolBuilder): List[String] =
                sym.allOverriddenSymbols.map(_.symbolName).toList
    end SymbolOps

    object LocalSymbol:
        def unapply(symbolInfo: SymbolInformation): Option[Int] =
            match symbolInfo.symbol:
            case locals(ints: String):
                bi = BigInt(ints)
                if bi.isValidInt: Some(bi.toInt) else: `None`
            case _: `None`
    end LocalSymbol

    extension (char: Char):
        private inline def isGlobalTerminal =
            match (char: @switch):
            case c'/' | c'.' | c'#' | c']' | c')': True
            case _: False

    witness object StringOps extends AnyRef:
        extension (symbol: String):
            def isSymbol: Boolean = not symbol.isEmpty
            def isRootPackage: Boolean = RootPackage == symbol
            def isEmptyPackage: Boolean = EmptyPackage == symbol
            def isGlobal: Boolean = not symbol.isEmpty and not symbol.isMulti and symbol.last.isGlobalTerminal

            def isLocal: Boolean =
                not symbol.isEmpty and not symbol.isMulti and not symbol.last.isGlobalTerminal

            def isMulti: Boolean = symbol.startsWith(";")
            def isConstructor: Boolean = ctor.matches(symbol)
            def isPackage: Boolean = not symbol.isEmpty and not symbol.isMulti and symbol.last == c'/'
            def isTerm: Boolean = not symbol.isEmpty and not symbol.isMulti and symbol.last == c'.'
            def isType: Boolean = not symbol.isEmpty and not symbol.isMulti and symbol.last == c'#'
            def isTypeParameter: Boolean = not symbol.isEmpty and not symbol.isMulti and symbol.last == c']'
            def isParameter: Boolean = not symbol.isEmpty and not symbol.isMulti and symbol.last == c')'
            def desc: Descriptor = if isGlobal: DescriptorParser(symbol)._1 else: Descriptor.`None`

            def unescapeUnicode =
                unicodeEscape.replaceAllIn(symbol, m => String.valueOf(Integer.parseInt(m.group(1), 16).toChar))

            def isJavaIdent =
                symbol.nonEmpty and isJavaIdentifierStart(symbol.head) and symbol.tail.forall(isJavaIdentifierPart)
    end StringOps

    witness object InfoOps extends AnyRef:
        extension (info: SymbolInformation):
            def isAbstract: Boolean = (info.properties & SymbolInformation.Property.ABSTRACT.value) != 0
            def isFinal: Boolean = (info.properties & SymbolInformation.Property.FINAL.value) != 0
            def isSealed: Boolean = (info.properties & SymbolInformation.Property.SEALED.value) != 0
            def isImplicit: Boolean = (info.properties & SymbolInformation.Property.IMPLICIT.value) != 0
            def isLazy: Boolean = (info.properties & SymbolInformation.Property.LAZY.value) != 0
            def isCase: Boolean = (info.properties & SymbolInformation.Property.CASE.value) != 0
            def isCovariant: Boolean = (info.properties & SymbolInformation.Property.COVARIANT.value) != 0

            def isContravariant: Boolean =
                (info.properties & SymbolInformation.Property.CONTRAVARIANT.value) != 0

            def isPrimary: Boolean = (info.properties & SymbolInformation.Property.PRIMARY.value) != 0
            def isVal: Boolean = (info.properties & SymbolInformation.Property.VAL.value) != 0
            def isVar: Boolean = (info.properties & SymbolInformation.Property.VAR.value) != 0
            def isStatic: Boolean = (info.properties & SymbolInformation.Property.STATIC.value) != 0
            def isEnum: Boolean = (info.properties & SymbolInformation.Property.ENUM.value) != 0
            def isDefault: Boolean = (info.properties & SymbolInformation.Property.DEFAULT.value) != 0
            def isGiven: Boolean = (info.properties & SymbolInformation.Property.GIVEN.value) != 0
            def isInline: Boolean = (info.properties & SymbolInformation.Property.INLINE.value) != 0
            def isOpen: Boolean = (info.properties & SymbolInformation.Property.OPEN.value) != 0
            def isTransparent: Boolean = (info.properties & SymbolInformation.Property.TRANSPARENT.value) != 0
            def isInfix: Boolean = (info.properties & SymbolInformation.Property.INFIX.value) != 0
            def isOpaque: Boolean = (info.properties & SymbolInformation.Property.OPAQUE.value) != 0
            def isUnknownKind: Boolean = info.kind.isUnknownKind
            def isLocal: Boolean = info.kind.isLocal
            def isField: Boolean = info.kind.isField
            def isMethod: Boolean = info.kind.isMethod
            def isConstructor: Boolean = info.kind.isConstructor
            def isMacro: Boolean = info.kind.isMacro
            def isType: Boolean = info.kind.isType
            def isParameter: Boolean = info.kind.isParameter
            def isSelfParameter: Boolean = info.kind.isSelfParameter
            def isTypeParameter: Boolean = info.kind.isTypeParameter
            def isObject: Boolean = info.kind.isObject
            def isPackage: Boolean = info.kind.isPackage
            def isPackageObject: Boolean = info.kind.isPackageObject
            def isClass: Boolean = info.kind.isClass
            def isTrait: Boolean = info.kind.isTrait
            def isInterface: Boolean = info.kind.isInterface
    end InfoOps

    witness object RangeOps extends AnyRef:
        extension (range: Range) def hasLength = range.endLine > range.startLine or range.endCharacter > range.startCharacter
    end RangeOps

    private def compareRange(x: Option[Range], y: Option[Range]): Int =
        match (x, y):
        case (`None`, _) | (_, `None`): 0
        case (Some(a), Some(b)):
            byLine = Integer.compare(a.startLine, b.startLine)
            if (byLine != 0): byLine else: #[ byCharacter ]# Integer.compare(a.startCharacter, b.startCharacter)

    witness val given_Ordering_SymbolOccurrence: Ordering[SymbolOccurrence] =
        (x, y) => compareRange(x.range, y.range)
    """ Sort symbol occurrences by their start position."""

    witness val given_Ordering_SymbolInformation: Ordering[SymbolInformation] =
        Ordering.by[SymbolInformation, String](_.symbol)(using IdentifierOrdering())

    witness val given_Ordering_Diagnostic: Ordering[Diagnostic] =
        (x, y) => compareRange(x.range, y.range)

    witness val given_Ordering_Synthetic: Ordering[Synthetic] = (x, y) => compareRange(x.range, y.range)

    private class IdentifierOrdering extends Ordering[String]:
        """A comparator for identifier like "Predef" or "Function10".

           Difference from the default string comparator:
           - orders numbers by their numerical value instead of lexicographical
             - Good: `Function1`, `Function2`,  `Function10`
             - Bad:  `Function1`, `Function10`, `Function2`

           taken from https://github.com/scalameta/scalameta/blob/master/semanticdb/metap/src/main/scala/scala/meta/internal/metap/IdentifierOrdering.scala
        """
        override def compare(o1: String, o2: String): Int =
            len = math.min(o1.length, o2.length)
            var i := 0
            while i < len:
                a = o1.charAt(i)
                b = o2.charAt(i)
                if a.isDigit and b.isDigit:
                    byDigit = Integer.compare(toDigit(o1, i), toDigit(o2, i))
                    if (byDigit != 0): return byDigit else: i := seekNonDigit(o1, i)
                else:
                    result = Character.compare(a, b)
                    if result != 0: return result
                    i += 1
            Integer.compare(o1.length, o2.length)
        end compare

        private def seekNonDigit(str: String, i: Int): Int =
            var curr := i
            while curr < str.length and str.charAt(curr).isDigit: curr += 1
            curr
        end seekNonDigit

        private def toDigit(str: String, i: Int): Int =
            Integer.parseUnsignedInt(str.substring(i, seekNonDigit(str, i)))
        end toDigit
    end IdentifierOrdering
end Scala3
