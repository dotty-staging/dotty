# package dotty.tools.dotc.semanticdb
from .Access import PrivateAccess, PrivateThisAccess, PrivateWithinAccess, ProtectedAccess, ProtectedThisAccess, ProtectedWithinAccess, PublicAccess
from .Constant import BooleanConstant, ByteConstant, CharConstant, DoubleConstant, FloatConstant, IntConstant, LongConstant, NullConstant, ShortConstant, StringConstant, UnitConstant
from .Signature import ClassSignature, MethodSignature, TypeSignature, ValueSignature
from .Tree import ApplyTree, FunctionTree, IdTree, LiteralTree, MacroExpansionTree, OriginalTree, SelectTree, TypeApplyTree
from .Type import AnnotatedType, ByNameType, ConstantType, ExistentialType, IntersectionType, LambdaType, MatchType, RepeatedType, SingleType, StructuralType, SuperType, ThisType, TypeRef, UnionType, UniversalType, WithType
from .dotty.tools.dotc import semanticdb as s
from scala.collection import mutable
from .dotty.tools.dotc.semanticdb.Scala3 import witness *
from .SymbolInformation.Kind import *
from .dotty.tools.dotc.util import SourceFile

private[semanticdb] open class SymbolInformationPrinter(symtab: PrinterSymtab):
    open val notes = InfoNotes()
    open val infoPrinter = InfoPrinter(notes)

    open def pprintSymbolInformation(info: SymbolInformation): String =
        sb = new StringBuilder
        sb.append(info.symbol).append(" => ")
        sb.append(infoPrinter.pprint(info))
        sb.toString

    open class InfoNotes:
        private val noteSymtab = mutable.Map[String, SymbolInformation]()

        open def enter(info: SymbolInformation) =
            if (symtab.info(info.symbol).isEmpty and info.kind != UNKNOWN_KIND): noteSymtab(info.symbol) := info

        open def visit(sym: String): SymbolInformation =
            symtabInfo = noteSymtab.get(sym).orElse(symtab.info(sym))
            symtabInfo.getOrElse:
                displayName = if sym.isGlobal: sym.desc.value else: sym
                SymbolInformation(symbol = sym, displayName = displayName)
    end InfoNotes

    open class InfoPrinter(notes: InfoNotes):
        private enum SymbolStyle:
            case Reference, Definition

        open def pprint(info: SymbolInformation): String =
            sb = new StringBuilder
            annotStr = info.annotations.map(pprint).mkString(" ")
            if annotStr.nonEmpty: sb.append(annotStr + " ")
            sb.append(accessString(info.access))
            if info.isAbstract: sb.append("abstract ")
            if info.isFinal: sb.append("final ")
            if info.isSealed: sb.append("sealed ")
            if info.isImplicit: sb.append("implicit ")
            if info.isLazy: sb.append("lazy ")
            if info.isCase: sb.append("case ")
            if info.isCovariant: sb.append("covariant ")
            if info.isContravariant: sb.append("contravariant ")
            if info.isVal: sb.append("val ")
            if info.isVar: sb.append("var ")
            if info.isStatic: sb.append("static ")
            if info.isPrimary: sb.append("primary ")
            if info.isEnum: sb.append("enum ")
            if info.isDefault: sb.append("default ")
            if info.isGiven: sb.append("given ")
            if info.isInline: sb.append("inline ")
            if info.isOpen: sb.append("open ")
            if info.isTransparent: sb.append("transparent ")
            if info.isInfix: sb.append("infix ")
            if info.isOpaque: sb.append("opaque ")
            match info.kind:
            case LOCAL: sb.append("local ")
            case FIELD: sb.append("field ")
            case METHOD: sb.append("method ")
            case CONSTRUCTOR: sb.append("ctor ")
            case MACRO: sb.append("macro ")
            case TYPE: sb.append("type ")
            case PARAMETER: sb.append("param ")
            case SELF_PARAMETER: sb.append("selfparam ")
            case TYPE_PARAMETER: sb.append("typeparam ")
            case OBJECT: sb.append("object ")
            case PACKAGE: sb.append("package ")
            case PACKAGE_OBJECT: sb.append("package object ")
            case CLASS: sb.append("class ")
            case TRAIT: sb.append("trait ")
            case INTERFACE: sb.append("interface ")
            case UNKNOWN_KIND | Unrecognized(_): sb.append("unknown ")
            sb.append(s"{info.displayName}{info.prefixBeforeTpe}{pprint(info.signature)}")
            match info.overriddenSymbols:
            case Nil: ()
            case all: sb.append(s" <: {all.mkString(", ")}")
            sb.toString

        private def pprintDef(info: SymbolInformation) =
            notes.enter(info)
            pprint(info.symbol, SymbolStyle.Definition)

        open def pprintRef(sym: String): String = pprint(sym, SymbolStyle.Reference)
        private def pprintDef(sym: String): String = pprint(sym, SymbolStyle.Definition)

        private def pprint(sym: String, style: SymbolStyle): String =
            info = notes.visit(sym)
            match style:
            case SymbolStyle.Reference: info.displayName
            case SymbolStyle.Definition: pprint(info)

        private def pprint(sig: Signature): String =
            match sig:
            case ClassSignature(tparams, parents, _self_, decls):
                sb = new StringBuilder
                if (tparams.infos.nonEmpty): sb.append(tparams.infos.map(pprintDef).mkString("[", ", ", "] "))
                if (parents.nonEmpty): sb.append(parents.map(pprint).mkString("extends ", " with ", " "))
                if (_self_.isDefined or decls.infos.nonEmpty):
                    selfStr = if (_self_.isDefined): s"self: {pprint(_self_)} =>" else: ""
                    declsStr = if (decls.infos.nonEmpty): s"+{decls.infos.length} decls" else: ""
                    sb.append(s"{{ {selfStr} {declsStr} }}")
                sb.toString
            case MethodSignature(tparams, paramss, res):
                sb = new StringBuilder
                if (tparams.infos.nonEmpty): sb.append(tparams.infos.map(pprintDef).mkString("[", ", ", "]"))
                paramss.foreach: params =>
                    paramsStr = params.infos.map(pprintDef).mkString("(", ", ", ")")
                    sb.append(paramsStr)
                sb.append(s": {pprint(res)}")
                sb.toString
            case TypeSignature(tparams, lo, hi):
                sb = new StringBuilder
                if (tparams.infos.nonEmpty): sb.append(tparams.infos.map(pprintDef).mkString("[", ", ", "]"))
                if (lo == hi): sb.append(s" = {pprint(lo)}")
                else:
                    match lo:
                    case TypeRef(Type.Empty, "scala/Nothing#", Nil): ()
                    case lo: sb.append(s" >: {pprint(lo)}")
                    match hi:
                    case TypeRef(Type.Empty, "scala/Any#", Nil): ()
                    case TypeRef(Type.Empty, "java/lang/Object#", Nil): ()
                    case hi: sb.append(s" <: {pprint(hi)}")
                sb.toString
            case ValueSignature(tpe): pprint(tpe)
            case _: "<?>"

        #[protected]# open def pprint(tpe: Type): String =
            def prefix(tpe: Type): String =
                match tpe:
                case TypeRef(pre, sym, args):
                    preStr =
                        match pre:
                        case (_: SingleType) | (_: ThisType) | (_: SuperType): s"{prefix(pre)}."
                        case Type.Empty: ""
                        case _: s"{prefix(pre)}#"

                    argsStr = if (args.nonEmpty): args.map(normal).mkString("[", ", ", "]") else: ""
                    s"{preStr}{pprintRef(sym)}{argsStr}"
                case SingleType(pre, sym):
                    match pre:
                    case Type.Empty: pprintRef(sym)
                    case _: s"{prefix(pre)}.{pprintRef(sym)}"
                case ThisType(sym): s"{pprintRef(sym)}.this"
                case SuperType(pre, sym): s"{prefix(pre)}.super[{pprintRef(sym)}]"
                case ConstantType(const): pprint(const)
                case IntersectionType(types): types.map(normal).mkString(" & ")
                case UnionType(types): types.map(normal).mkString(" | ")
                case WithType(types): types.map(normal).mkString(" with ")
                case StructuralType(utpe, decls):
                    declsStr =
                        if (decls.infos.nonEmpty): s"{{ {decls.infos.map(pprintDef).mkString("; ")} }}" else: "{}"

                    s"{normal(utpe)} {declsStr}"
                case AnnotatedType(anns, utpe): s"{normal(utpe)} {anns.map(pprint).mkString(" ")}"
                case ExistentialType(utpe, decls):
                    sdecls = decls.infos.map(pprintDef).mkString("; ")
                    sutpe = normal(utpe)
                    s"{sutpe} forSome {{ {sdecls} }}"
                case UniversalType(tparams, utpe):
                    params = tparams.infos.map(_.displayName).mkString("[", ", ", "]")
                    resType = normal(utpe)
                    s"{params} => {resType}"
                case ByNameType(utpe): s"=> {normal(utpe)}"
                case RepeatedType(utpe): s"{normal(utpe)}*"
                case MatchType(scrutinee, cases):
                    casesStr =
                        cases.map(caseType => s"{pprint(caseType.key)} => {pprint(caseType.body)}").mkString(", ")

                    s"{pprint(scrutinee)} match {{ {casesStr} }}"
                case LambdaType(tparams, res):
                    params = tparams.infos.map(_.displayName).mkString("[", ", ", "]")
                    resType = normal(res)
                    s"{params} =>> {resType}"
                case x: "<?>"

            def normal(tpe: Type): String =
                match tpe:
                case (_: SingleType) | (_: ThisType) | (_: SuperType): s"{prefix(tpe)}.type"
                case _: prefix(tpe)

            normal(tpe)

        private def pprint(ann: Annotation): String =
            match ann.tpe:
            case Type.Empty: s"@<?>"
            case tpe: s"@{pprint(tpe)}"

        #[protected]# open def pprint(const: Constant): String =
            match const:
            case Constant.Empty: "<?>"
            case UnitConstant(): "()"
            case BooleanConstant(True): "true"
            case BooleanConstant(False): "false"
            case ByteConstant(value): value.toByte.toString
            case ShortConstant(value): value.toShort.toString
            case CharConstant(value): s"'{value.toChar.toString}'"
            case IntConstant(value): value.toString
            case LongConstant(value): s"{value.toString}L"
            case FloatConstant(value): s"{value.toString}f"
            case DoubleConstant(value): value.toString
            case StringConstant(value): "\"" + value + "\""
            case NullConstant(): "null"

        private def accessString(access: Access): String =
            match access:
            case Access.Empty: ""
            case (_: PublicAccess): ""
            case (_: PrivateAccess): "private "
            case (_: ProtectedAccess): "protected "
            case (_: PrivateThisAccess): "private[this] "
            case (_: ProtectedThisAccess): "protected[this] "
            case PrivateWithinAccess(ssym): s"private[{ssym}] "
            case ProtectedWithinAccess(ssym): s"protected[{ssym}] "

        extension (scope: Scope):
            private def infos: List[SymbolInformation] =
                if (scope.symlinks.nonEmpty):
                    scope.symlinks.map(symbol => SymbolInformation(symbol = symbol)).toList
                else: scope.hardlinks.toList

        extension (scope: Option[Scope]):
            private def infos: List[SymbolInformation] =
                match scope:
                case Some(s): s.infos
                case `None`: Nil
    end InfoPrinter
end SymbolInformationPrinter

extension (info: SymbolInformation):
    private[semanticdb] def prefixBeforeTpe: String =
        match info.kind:
        case LOCAL | FIELD | PARAMETER | SELF_PARAMETER | UNKNOWN_KIND | Unrecognized(_): ": "
        case METHOD | CONSTRUCTOR | MACRO | TYPE | TYPE_PARAMETER | OBJECT | PACKAGE | PACKAGE_OBJECT | CLASS | TRAIT | INTERFACE:
            " "

private[semanticdb] trait PrinterSymtab:
    def info(symbol: String): Option[SymbolInformation]

private[semanticdb] object PrinterSymtab:
    def fromTextDocument(doc: TextDocument): PrinterSymtab =
        map = doc.symbols.map(info => (info.symbol, info)).toMap
        new PrinterSymtab:
            override def info(symbol: String): Option[SymbolInformation] = map.get(symbol)

private[semanticdb] def processRange(sb: StringBuilder, range: Range): Unit =
    sb.append(c'[').append(range.startLine).append(c':').append(range.startCharacter).append("..").append(range.endLine).append(c':').append(range.endCharacter).append:
        "):"

private[semanticdb] open class SyntheticPrinter(symtab: PrinterSymtab, source: SourceFile) extends SymbolInformationPrinter(symtab):
    open def pprint(synth: Synthetic): String =
        sb = new StringBuilder
        notes = InfoNotes()
        treePrinter = TreePrinter(source, synth.range, notes)
        match synth.range:
        case Some(range):
            processRange(sb, range)
            sb.append(source.substring(range))
        case `None`: sb.append("[):")
        sb.append(" => ")
        sb.append(treePrinter.pprint(synth.tree))
        sb.toString

    extension (source: SourceFile):
        private def substring(range: Option[s.Range]): String =
            match range:
            case Some(range): source.substring(range)
            case `None`: ""

        private def substring(range: s.Range): String =
            def lineLength(line: Int): Int =
                """ get the line length of a given line"""
                isLastLine = source.lineToOffsetOpt(line).nonEmpty and source.lineToOffsetOpt(line + 1).isEmpty
                if isLastLine: source.textContent().length - source.lineToOffset(line) - 1
                else: source.lineToOffset(line + 1) - source.lineToOffset(line) - 1
                # -1 for newline char

            start =
                source.lineToOffset(range.startLine) + math.min(range.startCharacter, lineLength(range.startLine))

            end = source.lineToOffset(range.endLine) + math.min(range.endCharacter, lineLength(range.endLine))
            source.textContent().substring(start, end)

    # def pprint(tree: s.Tree, range: Option[Range]): String =
    open class TreePrinter(source: SourceFile, originalRange: Option[Range], notes: InfoNotes) extends InfoPrinter(notes):
        open def pprint(tree: Tree): String =
            sb = new StringBuilder
            processTree(tree)(using sb)
            sb.toString

        private def rep[T](xs: Seq[T], seq: String)(f: T => Unit)(using sb: StringBuilder): Unit =
            xs.zipWithIndex.foreach: (x, i) =>
                if i != 0: sb.append(seq)
                f(x)

        private def processTree(tree: Tree)(using sb: StringBuilder): Unit =
            match tree:
            case (tree: ApplyTree):
                processTree(tree.function)
                sb.append("(")
                rep(tree.arguments, ", ")(processTree)
                sb.append(")")
            case (tree: FunctionTree):
                sb.append("{")
                sb.append("(")
                rep(tree.parameters, ", ")(processTree)
                sb.append(") =>")
                processTree(tree.body)
                sb.append("}")
            case (tree: IdTree): sb.append(pprintRef(tree.symbol))
            case (tree: LiteralTree): sb.append(pprint(tree.constant))
            case (tree: MacroExpansionTree):
                sb.append("(`macro-expandee` : `")
                sb.append(pprint(tree.tpe))
                sb.append(")")
            case (tree: OriginalTree):
                if (tree.range == originalRange and originalRange.nonEmpty): sb.append("*")
                else:
                    sb.append("orig(")
                    sb.append(source.substring(tree.range))
                    sb.append(")")
            case (tree: SelectTree):
                processTree(tree.qualifier)
                sb.append(".")
                match tree.id:
                case Some(tree): processTree(tree)
                case `None`: ()
            case (tree: TypeApplyTree):
                processTree(tree.function)
                sb.append("[")
                rep(tree.typeArguments, ", ")(t => sb.append(pprint(t)))
                sb.append("]")
            case _: sb.append("<?>")
end SyntheticPrinter
