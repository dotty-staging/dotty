package dotty.tools
package dotc
package printing

import core.*
import Contexts.*, Flags.*, Names.*, NameOps.*, StdNames.*, Constants.*
import NameKinds.WildcardParamName
import ast.{Trees, untpd}
import untpd.*
import Texts.*
import util.Chars
import magic.Tokens

/** A printer for untyped trees that come from Magic (`.mc`) sources. Trees are
 *  printed in Magic syntax, in a form that parses back to the same trees.
 *
 *  Since newlines and indentation are significant in Magic, the printer lays out
 *  lines itself instead of relying on the line breaking of `Text`. A tree is first
 *  converted to a `Doc`, which describes lines with indentation levels, and then
 *  to a `Vertical` text whose elements are single lines.
 */
class MagicPrinter(scalaPrinter: RefinedPrinter)(using Context):
  import MagicPrinter.*

  /** Are we printing a pattern? */
  private var inPattern = false

  /** Are we printing a type? */
  private var inType = false

  /** Can lines be broken to keep them short? This is the case in tail positions
   *  of statements, where nothing follows on the same line.
   */
  private var breaksAllowed = true

  private def noBreaks[T](op: => T): T =
    val saved = breaksAllowed
    breaksAllowed = false
    try op finally breaksAllowed = saved

  private def inMode[T](pattern: Boolean, tpe: Boolean)(op: => T): T =
    val savedPattern = inPattern
    val savedType = inType
    inPattern = pattern
    inType = tpe
    try op finally
      inPattern = savedPattern
      inType = savedType

  def toText(tree: Tree): Text =
    val doc = tree match
      case tree: PackageDef => topLevel(tree)
      case _ => stat(tree)
    val lines = doc.render
    if lines.length == 1 then Str(lines.head)
    else Text.lines(lines.map(Str(_)))

/* ------------- Names, literals, modifiers --------------------------------- */

  private def nameStr(name: Name): String =
    if name.is(WildcardParamName) || name == nme.WILDCARD || name == tpnme.WILDCARD then "_"
    else
      val str = name.toString
      if keywordNames.contains(str) then s"`$str`" else str

  private def idStr(tree: Tree, name: Name): String =
    if tree.hasAttachment(Trees.Backquoted) && !name.is(WildcardParamName) then s"`$name`"
    else nameStr(name)

  private def opStr(op: Ident): String = op.name match
    case nme.not_in => "not in"
    case nme.is_not => "is not"
    case name if keywordOps.contains(name.toString) => name.toString
    case name => idStr(op, name)

  private def quoted(str: String): String =
    val sb = StringBuilder("\"")
    for ch <- str do sb.append(escaped(ch))
    sb.append('"').toString

  private def escaped(ch: Char): String = ch match
    case '"' => "\\\""
    case '\\' => "\\\\"
    case '\n' => "\\n"
    case '\t' => "\\t"
    case '\r' => "\\r"
    case '\b' => "\\b"
    case '\f' => "\\f"
    case _ if ch < ' ' || Character.isISOControl(ch) => f"\\u${ch.toInt}%04x"
    case _ => ch.toString

  private def literalStr(const: Constant): String = const.tag match
    case StringTag => quoted(const.stringValue)
    case BooleanTag => if const.booleanValue then "True" else "False"
    case NullTag => "None"
    case UnitTag => "()"
    case _ => const.value.toString

  private def numberStr(digits: String, kind: NumberKind): String = kind match
    case NumberKind.Whole(16) => insertPrefix(digits, "0x")
    case NumberKind.Whole(2) => insertPrefix(digits, "0b")
    case _ => digits

  private def insertPrefix(digits: String, prefix: String) =
    if digits.startsWith("-") then "-" + prefix + digits.drop(1) else prefix + digits

  /** A docstring, as a triple-quoted string if that reproduces the string exactly,
   *  otherwise as a regular string literal.
   */
  private def docstring(str: String): Doc =
    val trimmable = str.takeWhile(_ != '\n').forall(Chars.isWhitespace) && str.contains('\n')
    if str.contains("\"\"\"") || str.contains('\\') || str.endsWith("\"") || trimmable then
      Doc(quoted(str))
    else
      val lines = str.split("\n", -1).toList
      lines.tail.foldLeft(Doc("\"\"\"" + lines.head))((doc, line) => doc.over(Doc.raw(line)))
        ~ "\"\"\""

  private def modsStr(mods: Modifiers, isUsingParam: Boolean = false): String =
    val annots = mods.annotations.map(annotStr)
    val keywords = mods.mods.flatMap:
      case _: Mod.Private =>
        if mods.privateWithin.isEmpty then Some("private")
        else Some(s"private[${nameStr(mods.privateWithin)}]")
      case _: Mod.Lazy => Some("lazy")
      case _: Mod.Opaque => Some("opaque")
      case _: Mod.Override => Some("override")
      case _: Mod.Sealed => Some("sealed")
      case _: Mod.Open => Some("open")
      case _: Mod.Given => if isUsingParam then None else Some("witness")
      case _: Mod.Inline => Some("inline")
      case _: Mod.Transparent => Some("transparent")
      case _: Mod.Into => Some("into")
      case _: Mod.Erased => Some("erased")
      case _: Mod.Update => Some("update")
      case _: Mod.MagicConsume => Some("consume")
      case _ => None // `var` and `case` are printed with the definition keyword
    (annots ++ keywords).map(_ + " ").mkString

  private def isCase(mods: Modifiers) = mods.mods.exists(_.isInstanceOf[Mod.MagicCase])

  private def annotStr(annot: Tree): String =
    def recur(t: Tree): String = t match
      case Apply(fn, Nil) if isNewSelect(fn) => recur(fn)
      case Apply(fn, args) => recur(fn) + argsStr(args, isUsing(t))
      case Select(New(tpt), nme.CONSTRUCTOR) => typ(tpt).text
      case _ => expr(t).text
    "@" + recur(annot)

  private def isNewSelect(t: Tree) = t match
    case Select(New(_), nme.CONSTRUCTOR) => true
    case _ => false

  private def isUsing(t: Tree) = t match
    case t: Apply => t.applyKind == Trees.ApplyKind.Using
    case _ => false

  private def argsStr(args: List[Tree], using: Boolean): String =
    commaSep(args.map(expr)).text match
      case str => (if using then "(using " else "(") + str + ")"

/* ------------- Statements and definitions -------------------------------- */

  private def topLevel(tree: PackageDef): Doc =
    // The package is implied by the location of the source file
    val stats = tree.stats match
      case (mdef @ ModuleDef(_, impl)) :: Nil if mdef.hasAttachment(TopLevelWrapper) =>
        impl.body
      case stats => stats
    statsDoc(stats)

  /** Statements on separate lines. Multi-line definitions are separated by blank lines. */
  private def statsDoc(stats: List[Tree]): Doc =
    var result: Doc | Null = null
    var prevIsMultiLineDef = false
    for t <- stats if !t.isEmpty do
      val doc = stat(t)
      val isMultiLineDef = isDefinition(t) && !doc.isSingleLine
      result =
        if result == null then doc
        else if isMultiLineDef || prevIsMultiLineDef then result.nn.over(Doc.blank).over(doc)
        else result.nn.over(doc)
      prevIsMultiLineDef = isMultiLineDef
    if result == null then Doc("") else result.nn

  private def isDefinition(t: Tree) = t match
    case _: MemberDef | _: ExtMethods => true
    case _ => false

  private def stat(tree: Tree): Doc = inMode(pattern = false, tpe = false):
    val savedBreaks = breaksAllowed
    breaksAllowed = true
    val doc = try statCore(tree) finally breaksAllowed = savedBreaks
    tree match
      case tree: MemberDef =>
        // A trailing docstring is not indented, since at the indentation of a
        // multi-line body it would be parsed as the result of the body.
        val withDoc = tree.rawComment match
          case Some(comment) if !hasLeadingDoc(tree) => doc.over(docstring(comment.raw))
          case _ => doc
        if tree.hasEndMarker then withDoc.over(Doc(s"end ${nameStr(tree.name)}"))
        else withDoc
      case _ => doc
  end stat

  private def statCore(tree: Tree): Doc = tree match
    case tree: ValDef => valDef(tree)
    case tree: DefDef => defDef(tree)
    case tree: TypeDef => typeDef(tree)
    case tree: ModuleDef => moduleDef(tree)
    case tree: PatDef => patDef(tree)
    case tree: ExtMethods => extMethods(tree)
    case tree: Import => importDoc("import", tree.expr, tree.selectors)
    case tree: Export => importDoc("export", tree.expr, tree.selectors)
    case _ => expr(tree)

  /** Is the docstring of `tree` printed as the first statement of its body? */
  private def hasLeadingDoc(tree: MemberDef): Boolean = tree match
    case tree: ValOrDefDef => tree.rhs.isInstanceOf[Block]
    case TypeDef(_, impl: Template) => !tree.mods.isAllOf(EnumCase)
    case tree: ModuleDef => !tree.mods.isAllOf(EnumCase)
    case _ => false

  private def leadingDoc(tree: MemberDef): List[Doc] =
    if hasLeadingDoc(tree) then tree.rawComment.map(c => docstring(c.raw)).toList
    else Nil

  private def valDef(tree: ValDef): Doc =
    val ValDef(name, tpt, _) = tree
    val mods = tree.mods
    if name == nme.self && mods.flags.isEmpty && tree.rhs.isEmpty && !isInferred(tpt) then
      Doc("val self: ") ~ typ(tpt)
    else
      val isSimple = mods.isAllOf(PrivateLocal) && !mods.is(Mutable)
        && !mods.mods.exists(_.isInstanceOf[Mod.Private])
      val keyword =
        if mods.is(Mutable) then "var "
        else if isSimple then ""
        else "val "
      val head = Doc(modsStr(mods) + keyword + idStr(tree, name)) ~ typedOpt(tpt)
      if tree.rhs.isEmpty then head
      else rhsDoc(head, if mods.is(Mutable) then ":=" else "=", tree.rhs, leadingDoc(tree))

  private def typedOpt(tpt: Tree): Doc =
    if isInferred(tpt) then Doc("") else Doc(": ") ~ typ(tpt)

  /** Is `tpt` a missing type? */
  private def isInferred(tpt: Tree) = tpt.isEmpty || tpt.isInstanceOf[TypeTree]

  private def defDef(tree: DefDef): Doc =
    val DefDef(name, paramss, tpt, _) = tree
    val head = Doc(modsStr(tree.mods) + "def " + idStr(tree, name))
      ~ paramssDoc(paramss) ~ typedOpt(tpt)
    if tree.rhs.isEmpty then head
    else rhsDoc(head, "=", tree.rhs, leadingDoc(tree))

  private def paramssDoc(paramss: List[ParamClause], isClass: Boolean = false, isCaseClass: Boolean = false): Doc =
    var firstTermClause = true
    commaSep(paramss.map: clause =>
      clause match
        case (_: TypeDef) :: _ =>
          Doc("[") ~ commaSep(clause.map(tp => typeParam(tp.asInstanceOf[TypeDef]))) ~ "]"
        case _ =>
          val vparams = clause.asInstanceOf[List[ValDef]]
          val isFirst = firstTermClause
          firstTermClause = false
          termParamsDoc(vparams, isClass, isCaseClass && isFirst),
      sep = "")

  private def termParamsDoc(vparams: List[ValDef], isClass: Boolean, isFirstCaseClause: Boolean): Doc =
    val isUsing = vparams.nonEmpty && vparams.head.mods.is(Given)
    val isContextTypes = isUsing && vparams.forall(_.mods.is(Synthetic))
    val params =
      if isContextTypes then vparams.map(p => typ(p.tpt))
      else vparams.map(termParam(_, isClass, isFirstCaseClause))
    Doc(if isUsing then "(using " else "(") ~ commaSep(params) ~ ")"

  private def termParam(param: ValDef, isClass: Boolean, isFirstCaseClause: Boolean): Doc =
    val mods = param.mods
    val keyword =
      if !isClass then ""
      else if mods.is(Mutable) then "var "
      else if !mods.is(Local) && !isFirstCaseClause then "val "
      else ""
    val default = if param.rhs.isEmpty then Doc("") else Doc(" = ") ~ expr(param.rhs)
    Doc(modsStr(mods, isUsingParam = true) + keyword + idStr(param, param.name) + ": ")
      ~ typ(param.tpt) ~ default

  private def typeParam(tparam: TypeDef): Doc =
    val mods = tparam.mods
    val variance =
      if mods.is(Covariant) then "+"
      else if mods.is(Contravariant) then "-"
      else ""
    val hat = if tparam.hasAttachment(Trees.CaptureVar) then "^" else ""
    Doc(modsStr(mods) + variance + idStr(tparam, tparam.name) + hat) ~ boundsDoc(tparam.rhs)

  private def boundsDoc(rhs: Tree): Doc = rhs match
    case TypeBoundsTree(lo, hi, alias) =>
      val loDoc = if lo.isEmpty then Doc("") else Doc(" >: ") ~ typ(lo)
      val hiDoc = if hi.isEmpty then Doc("") else Doc(" <: ") ~ typ(hi)
      loDoc ~ hiDoc ~ (if alias.isEmpty then Doc("") else Doc(" = ") ~ typ(alias))
    case ContextBounds(bounds, cxBounds) =>
      val cbs = cxBounds.map:
        case ContextBoundTypeTree(tycon, _, ownName) =>
          typ(tycon) ~ (if ownName.isEmpty then "" else s" as ${nameStr(ownName)}")
        case cb => typ(cb)
      boundsDoc(bounds) ~ ": " ~ (if cbs.length == 1 then cbs.head else Doc("{") ~ commaSep(cbs) ~ "}")
    case _ => Doc("")

  private def typeDef(tree: TypeDef): Doc = tree.rhs match
    case impl: Template =>
      if tree.mods.isAllOf(EnumCase) then enumCase(tree.name, impl, tree.mods)
      else
        val keyword =
          if tree.mods.is(Trait) then "trait "
          else if tree.mods.is(Enum) then "enum "
          else if isCase(tree.mods) then "case class "
          else "class "
        Doc(modsStr(tree.mods) + keyword + idStr(tree, tree.name))
          ~ constrDoc(impl.constr, isCase(tree.mods))
          ~ templateDoc(impl, leadingDoc(tree))
    case rhs =>
      val hat = if tree.hasAttachment(Trees.CaptureVar) then "^" else ""
      val head = Doc(modsStr(tree.mods) + "type " + idStr(tree, tree.name) + hat)
      val (tparams, body) = rhs match
        case LambdaTypeTree(tparams, body) => (tparams, body)
        case _ => (Nil, rhs)
      val headWithParams =
        if tparams.isEmpty then head
        else head ~ "[" ~ commaSep(tparams.map(typeParam)) ~ "]"
      body match
        case _: TypeBoundsTree | _: ContextBounds => headWithParams ~ boundsDoc(body)
        case MatchTypeTree(bound, _, _) if !bound.isEmpty =>
          layoutRhs(headWithParams ~ " <: " ~ typ(bound), "=", typ(body), isBlock = false)
        case _ => layoutRhs(headWithParams, "=", typ(body), isBlock = false)

  private def constrDoc(constr: DefDef, isCaseClass: Boolean): Doc =
    val mods = modsStr(constr.mods)
    val (tparams, vparamss) = constr.paramss.span:
      case (_: TypeDef) :: _ => true
      case _ => false
    paramssDoc(tparams)
      ~ (if mods.isEmpty then "" else " " + mods.trim + (if vparamss.isEmpty then "" else " "))
      ~ paramssDoc(vparamss, isClass = true, isCaseClass)

  private def templateDoc(impl: Template, leading: List[Doc] = Nil): Doc =
    val (uses, derived) = impl.derived.partition(_.isInstanceOf[UseRef])
    val parents =
      if impl.parents.isEmpty then Doc("")
      else Doc(" extends ") ~ noBreaks(commaSep(impl.parents.map(parentDoc)))
    val derives =
      if derived.isEmpty then Doc("")
      else Doc(" derives ") ~ commaSep(derived.map(typ))
    val usesDoc =
      if uses.isEmpty then Doc("")
      else Doc(" uses ") ~ commaSep(uses.map(typ))
    val head = parents ~ derives ~ usesDoc
    val body = impl.body.filterNot(_.isEmpty)
    if body.isEmpty && leading.isEmpty then head
    else (head ~ ":").block(Doc.lines(leading :+ statsDoc(body)))

  private def parentDoc(parent: Tree): Doc = parent match
    case Apply(fn, args) =>
      parentDoc(fn) ~ argsDoc(args, isUsing(parent))
    case Select(New(tpt), nme.CONSTRUCTOR) => typ(tpt)
    case Annotated(arg, annot) => parentDoc(arg) ~ " " ~ annotStr(annot)
    case _ => typ(parent)

  private def moduleDef(tree: ModuleDef): Doc =
    if tree.mods.isAllOf(EnumCase) then enumCase(tree.name, tree.impl, tree.mods)
    else
      val keyword = if isCase(tree.mods) then "case object " else "object "
      Doc(modsStr(tree.mods) + keyword + idStr(tree, tree.name))
        ~ templateDoc(tree.impl, leadingDoc(tree))

  private def enumCase(name: Name, impl: Template, mods: Modifiers): Doc =
    val constr =
      if impl.constr.paramss.isEmpty && impl.constr.mods.flags.isEmpty then Doc("")
      else constrDoc(impl.constr, isCaseClass = true)
    Doc(modsStr(mods) + "case " + nameStr(name)) ~ constr ~ templateDoc(impl)

  private def patDef(tree: PatDef): Doc =
    val PatDef(mods, pats, _, rhs) = tree
    if mods.isAllOf(EnumCase) then
      Doc(modsStr(mods) + "case ") ~ commaSep(pats.map(expr))
    else
      val keyword = if mods.is(Mutable) then "var " else "val "
      val head = Doc(modsStr(mods) + keyword) ~ commaSep(pats.map(pat))
      rhsDoc(head, if mods.is(Mutable) then ":=" else "=", rhs)

  private def extMethods(tree: ExtMethods): Doc =
    val head = Doc("extension ") ~ paramssDoc(tree.paramss)
    tree.methods match
      case meth :: Nil =>
        val methDoc = stat(meth)
        if methDoc.isSingleLine then head ~ " " ~ methDoc
        else (head ~ ":").block(methDoc)
      case meths =>
        (head ~ ":").block(statsDoc(meths))

  private def importDoc(keyword: String, expr: Tree, selectors: List[ImportSelector]): Doc =
    def renamingStr(sel: ImportSelector) =
      if sel.renamed.isEmpty then "" else s" as ${expr2str(sel.renamed)}"
    def selectorStr(sel: ImportSelector) =
      if sel.imported.name == nme.WILDCARD then "*"
      else idStr(sel.imported, sel.imported.name) + renamingStr(sel)
    val source = qualStr(expr)
    selectors match
      case Nil =>
        Doc(s"$keyword $source")
      case (sel @ ImportSelector(imported, _, _)) :: Nil if imported.name.isEmpty =>
        Doc(s"$keyword $source${renamingStr(sel)}")
      case sel :: Nil if sel.imported.name != nme.WILDCARD && expr.isInstanceOf[RefTree] =>
        Doc(s"$keyword $source.${selectorStr(sel)}")
      case _ =>
        Doc(s"from $source $keyword ${selectors.map(selectorStr).mkString(", ")}")

  private def expr2str(t: Tree): String = expr(t).text

  /** A path that might be relative, i.e. start with `Select(EmptyTree, _)` */
  private def qualStr(t: Tree): String = t match
    case Select(qual, name) =>
      (if qual.isEmpty then "" else qualStr(qual)) + "." + idStr(t, name)
    case _ => expr2str(t)

/* ------------- Suites and blocks ------------------------------------------ */

  /** The statements of a block, or the expression itself if `tree` is not a block */
  private def blockDoc(tree: Tree, leading: List[Doc] = Nil): Doc = tree match
    case Block(stats, expr) =>
      Doc.lines(leading :+ statsDoc(stats :+ expr))
    case _ =>
      Doc.lines(leading :+ stat(tree))

  /** `prefix sep body`, where `body` goes on its own indented lines if it does not
   *  fit on a single line.
   */
  private def rhsDoc(prefix: Doc, sep: String, body: Tree, leading: List[Doc] = Nil): Doc =
    layoutRhs(prefix, sep, blockDoc(body, leading), body.isInstanceOf[Block])

  private def layoutRhs(prefix: Doc, sep: String, doc: Doc, isBlock: Boolean): Doc =
    val inline = prefix ~ s" $sep " ~ doc
    if doc.isSingleLine && !isBlock && fits(inline) then inline
    else (prefix ~ s" $sep").block(doc)

  /** `prefix: body` */
  private def suite(prefix: Doc, body: Tree): Doc =
    val doc = blockDoc(body)
    val inline = prefix ~ ": " ~ doc
    if doc.isSingleLine && !body.isInstanceOf[Block] && fits(inline) then inline
    else (prefix ~ ":").block(doc)

  /** Does the last line of `doc` fit within the maximal line width?
   *  Always true if lines cannot be broken.
   */
  private def fits(doc: Doc): Boolean =
    !breaksAllowed || doc.lastWidth <= MaxLineWidth

/* ------------- Expressions, patterns, and types --------------------------- */

  private def commaSep(docs: List[Doc], sep: String = ", "): Doc =
    if docs.isEmpty then Doc("")
    else docs.reduceLeft((a, b) => a ~ sep ~ b)

  private def argsDoc(args: List[Tree], using: Boolean): Doc = noBreaks:
    Doc(if using then "(using " else "(") ~ commaSep(args.map(expr)) ~ ")"

  private def typ(tree: Tree): Doc = inMode(pattern = inPattern, tpe = true)(noBreaks(expr(tree)))

  /** A pattern, or an expression that is followed by more text on the same line */
  private def pat(tree: Tree): Doc = inMode(pattern = true, tpe = false)(noBreaks(expr(tree)))
  private def prefixExpr(tree: Tree): Doc = noBreaks(expr(tree))

  private def expr(tree: Tree): Doc = tree match
    case EmptyTree => Doc("")
    case tree @ Ident(name) => Doc(idStr(tree, name))
    case tree @ Select(qual, name) =>
      if qual.isEmpty then Doc("." + idStr(tree, name))
      else prefixExpr(qual) ~ ("." + idStr(tree, name))
    case This(qual) =>
      Doc(if qual.name.isEmpty then "self" else s"self[${nameStr(qual.name)}]")
    case Super(This(qual), mix) =>
      val qualStr = if qual.name.isEmpty then "" else s"[${nameStr(qual.name)}]"
      val mixStr = if mix.name.isEmpty then "" else s"[${nameStr(mix.name)}]"
      Doc(s"super$qualStr$mixStr")
    case Literal(const) => Doc(literalStr(const))
    case Number(digits, kind) => Doc(numberStr(digits, kind))
    case InterpolatedString(id, segments) => interpolated(id, segments)
    case tree: Apply => applyDoc(tree)
    case TypeApply(fn, args) => prefixExpr(fn) ~ "[" ~ commaSep(args.map(typeArg)) ~ "]"
    case AppliedTypeTree(tycon, args) => typ(tycon) ~ "[" ~ commaSep(args.map(typeArg)) ~ "]"
    case Typed(e, tpt) => prefixExpr(e) ~ ": " ~ typ(tpt)
    case NamedArg(name, arg) => Doc(nameStr(name) + " = ") ~ expr(arg)
    case Assign(lhs, rhs) => prefixExpr(lhs) ~ " := " ~ expr(rhs)
    case InfixOp(left, op, right) =>
      val leftDoc = prefixExpr(left)
      val rightDoc = expr(right)
      val inline = leftDoc ~ s" ${opStr(op)} " ~ rightDoc
      val isLogical = op.name.toString == "and" || op.name.toString == "or"
      if rightDoc.isSingleLine && !right.isInstanceOf[Block] && (fits(inline) || !isLogical) then
        inline
      else suite(leftDoc ~ s" ${opStr(op)}", right)
    case PrefixOp(op, od) =>
      val opText = opStr(op)
      if opText == "not" then
        val odDoc = expr(od)
        if odDoc.isSingleLine && !od.isInstanceOf[Block] then Doc("not ") ~ odDoc
        else suite(Doc("not"), od)
      else Doc(opText) ~ prefixExpr(od)
    case PostfixOp(od, op) => prefixExpr(od) ~ opStr(op)
    case Parens(t) => Doc("(") ~ prefixExpr(t) ~ ")"
    case Tuple(ts) => noBreaks:
      val elems =
        if inType then ts.map:
          case NamedArg(name, tpt) => Doc(nameStr(name) + ": ") ~ typ(tpt)
          case t => typ(t)
        else ts.map(expr)
      Doc("(") ~ commaSep(elems) ~ ")"
    case SeqLiteral(elems, _) => noBreaks:
      Doc("[") ~ commaSep(elems.map(expr)) ~ "]"
    case SetOrDictLiteral(elems) => noBreaks:
      Doc("{") ~ commaSep(elems.map(dictItem)) ~ "}"
    case PostfixFor(e, enums) => noBreaks:
      val enumDocs = enums.map:
        case GenFrom(pat, rhs, checkMode) => genFrom(pat, rhs, checkMode)
        case GenAlias(pat, rhs) => genAlias(pat, rhs)
        case guard => Doc("if ") ~ expr(guard)
      dictItem(e) ~ " " ~ commaSep(enumDocs, " ")
    case PostfixIf(e, cond, elsep) => noBreaks:
      expr(e) ~ " if " ~ expr(cond) ~ " else " ~ expr(elsep)
    case tree: WildcardFunction => expr(tree.body)
    case tree: Function =>
      if tree.isType then functionType(tree) else lambda(tree)
    case PolyFunction(tparams, body) =>
      val params = Doc("[") ~ commaSep(tparams.map(tp => typeParam(tp.asInstanceOf[TypeDef]))) ~ "]"
      if tree.isType then params ~ " -> " ~ typ(body)
      else lambdaBody(params ~ " =>", body)
    case Block(Nil, e) => expr(e)
    case tree: Block => blockDoc(tree)
    case tree: If =>
      if tree.thenp.isEmpty then checkDoc(tree)
      else ifDoc(tree, if tree.isInline then "inline if" else "if")
    case tree: Match =>
      val keyword =
        if tree.isInline then "inline match"
        else "match"
      if tree.selector.isEmpty then Doc.lines(tree.cases.map(caseDef))
      else matchDoc(keyword, tree.selector, tree.cases)
    case WhileDo(cond, body) => suite(Doc("while ") ~ prefixExpr(cond), body)
    case ForDo(GenFrom(pat, rhs, checkMode) :: Nil, body) =>
      suite(genFrom(pat, rhs, checkMode), body)
    case TryExcept(body, excepts, finalizer) =>
      val exceptDocs = excepts.map:
        case Except(tpt, id, rhs) =>
          val head =
            if tpt.isEmpty then Doc("except")
            else
              val asStr = if id.name == nme.WILDCARD then "" else s" as ${nameStr(id.name)}"
              Doc("except ") ~ typ(tpt) ~ asStr
          suite(head, rhs)
      val finallyDoc =
        if finalizer.isEmpty then Nil else suiteExpr("finally", finalizer) :: Nil
      Doc.lines(suiteExpr("try", body) :: exceptDocs ++ finallyDoc)
    case Throw(exc) =>
      exc match
        case EmptyTree => Doc("raise")
        case Thicket(e :: cause :: Nil) => Doc("raise ") ~ prefixExpr(e) ~ " from " ~ expr(cause)
        case e => keywordExpr("raise", e)
    case Return(e, _) =>
      if e.isEmpty then Doc("return") else keywordExpr("return", e)
    case With(e, binding, body) =>
      val asStr = if binding.isEmpty then "" else s" as ${expr2str(binding)}"
      suite(Doc("with ") ~ prefixExpr(e) ~ asStr, body)
    case Break() => Doc("break")
    case Continue() => Doc("continue")
    case New(impl: Template) =>
      val parents =
        if impl.parents.isEmpty then Doc("")
        else Doc(" ") ~ noBreaks(commaSep(impl.parents.map(parentDoc)))
      val body = impl.body.filterNot(_.isEmpty)
      if body.isEmpty then Doc("new") ~ parents
      else (Doc("new") ~ parents ~ ":").block(statsDoc(body))
    case Annotated(arg, annot) =>
      if inType then prefixExpr(arg) ~ " " ~ annotStr(annot)
      else prefixExpr(arg) ~ ": " ~ annotStr(annot)
    case As(pat, id) => expr(pat) ~ s" as ${nameStr(id.name)}"
    case Alternative(alts) => commaSep(alts.map(expr), " | ")
    case Bind(name, Typed(Ident(nme.WILDCARD), tpt)) =>
      val mods = if tree.asInstanceOf[Bind].mods.is(Given) then "witness " else ""
      Doc(mods + nameStr(name) + ": ") ~ typ(tpt)
    case Bind(name, body) => expr(body) ~ s" as ${nameStr(name)}"
    // Types
    case SetTypeTree(elems) => Doc("{") ~ commaSep(elems.map(typ)) ~ "}"
    case Retains(tpt, capset) => typ(tpt) ~ "^" ~ typ(capset)
    case ReadOnly(ref) => expr(ref) ~ ".rd"
    case Only(ref, qualid) => expr(ref) ~ ".only[" ~ qualStr(qualid) ~ "]"
    case Exclude(ref, qualid) => expr(ref) ~ ".exclude[" ~ qualStr(qualid) ~ "]"
    case UseRef(ref, initially) => typ(ref) ~ (if initially then " initially" else "")
    case ImpureByNameTypeTree(tpt) => Doc("=> ") ~ typ(tpt)
    case ByNameTypeTree(CapturesAndResult(refs, tpt)) =>
      Doc("->{") ~ commaSep(refs.map(typ)) ~ "} " ~ typ(tpt)
    case ByNameTypeTree(tpt) => Doc("-> ") ~ typ(tpt)
    case TypeBoundsTree(_, _, _) =>
      Doc(if inPattern then "_" else "?") ~ boundsDoc(tree)
    case RefinedTypeTree(prefix, decls) =>
      val prefixDoc = prefix match
        case Typed(id: Ident, tpt) => Doc(nameStr(id.name) + ": ") ~ typ(tpt)
        case tpt => Doc("_: ") ~ typ(tpt)
      val declDocs = decls.map(stat(_))
      if declDocs.length == 1 && declDocs.head.isSingleLine then
        Doc("{") ~ prefixDoc ~ " with " ~ declDocs.head ~ "}"
      else
        (Doc("{") ~ prefixDoc ~ " with:").block(Doc.lines(declDocs)).over(Doc("}"))
    case MatchTypeTree(_, selector, cases) =>
      (Doc("match ") ~ typ(selector) ~ ":").over(Doc.lines(cases.map(typeCaseDef)))
    case SingletonTypeTree(ref) => expr(ref)
    case tree: TypeTree => Doc("")
    case Thicket(trees) => commaSep(trees.map(expr))
    case _ =>
      Doc(scalaPrinter.toTextAsScala(tree).mkString(Int.MaxValue))

  private def typeArg(arg: Tree): Doc = arg match
    case NamedArg(name, tpt) => Doc(nameStr(name) + " = ") ~ typ(tpt)
    case _ => typ(arg)

  private def dictItem(item: Tree): Doc = item match
    case Thicket(key :: value :: Nil) => expr(key) ~ ": " ~ expr(value)
    case _ => expr(item)

  private def genFrom(pattern: Tree, rhs: Tree, checkMode: GenCheckMode): Doc =
    val caseStr = if checkMode == GenCheckMode.FilterAlways then "case " else ""
    Doc("for " + caseStr) ~ pat(pattern) ~ " in " ~ prefixExpr(rhs)

  private def genAlias(pattern: Tree, rhs: Tree): Doc =
    Doc("for ") ~ pat(pattern) ~ " = " ~ prefixExpr(rhs)

  /** A SuiteExpr after `keyword`. This is `keyword expr`, or `keyword: block` if
   *  `expr` spans several lines. A `:` is avoided where possible, since it does not
   *  start a suite inside parentheses.
   */
  private def suiteExpr(keyword: String, e: Tree): Doc = keywordExpr(keyword, e)

  /** `keyword expr`, or `keyword: block` if `expr` spans several lines */
  private def keywordExpr(keyword: String, e: Tree): Doc =
    val doc = expr(e)
    val inline = Doc(keyword + " ") ~ doc
    if doc.isSingleLine && !e.isInstanceOf[Block] && fits(inline) then inline
    else suite(Doc(keyword), e)

  private def applyDoc(tree: Apply): Doc =
    val Apply(fn, args) = tree
    val fnDoc = fn match
      case Select(New(tpt), nme.CONSTRUCTOR) => Doc("new ") ~ typ(tpt)
      case _ => prefixExpr(fn)
    if args.isEmpty && isNewSelect(fn) then fnDoc
    else
      val inline = fnDoc ~ argsDoc(args, isUsing(tree))
      val canBeSuite = !isUsing(tree) && !inPattern && !inType && !isNewSelect(fn)
      args match
        case arg :: Nil if canBeSuite && (isSuiteArg(arg) || !fits(inline) && isSuiteable(arg)) =>
          arg match
            case Function(params, body) if !arg.isInstanceOf[WildcardFunction] =>
              lambdaBody(fnDoc ~ ": " ~ lambdaHead(params), body)
            case _ =>
              (fnDoc ~ ":").block(blockDoc(arg))
        case _ :: _ :: _ if !fits(inline) && inline.isSingleLine =>
          // one argument per line
          val argDocs = args.map(arg => prefixExpr(arg) ~ ",")
          fnDoc ~ Doc(if isUsing(tree) then "(using" else "(").over(Doc.lines(argDocs).indented).over(Doc(")"))
        case _ =>
          inline

  /** Can `arg` be written as a trailing suite `f: arg` and parse to the same tree? */
  private def isSuiteable(arg: Tree): Boolean = arg match
    case _: NamedArg | _: Typed | _: PostfixFor | _: Annotated => false
    case PrefixOp(op, _) => op.name != nme.raw.STAR && op.name != tpnme.raw.STAR
    case _ => true

  /** Is `arg` printed as a trailing suite `f: arg`? */
  private def isSuiteArg(arg: Tree): Boolean = arg match
    case Function(_, body) if !arg.isInstanceOf[WildcardFunction] && !arg.isType =>
      body.isInstanceOf[Block] || !expr(body).isSingleLine
    case Match(EmptyTree, _) | _: Block => true
    case _ => !expr(arg).isSingleLine

  private def lambdaHead(params: List[Tree]): Doc =
    val isContext = params.exists:
      case param: ValDef => param.mods.is(Given)
      case _ => false
    val paramsDoc = params match
      case (param: ValDef) :: Nil if isInferred(param.tpt) && !param.mods.is(Erased) =>
        Doc(idStr(param, param.name))
      case _ =>
        Doc("(") ~ commaSep(params.map:
          case param: ValDef =>
            val erased = if param.mods.is(Erased) then "erased " else ""
            Doc(erased + idStr(param, param.name)) ~ typedOpt(param.tpt)
          case param => expr(param)
        ) ~ ")"
    paramsDoc ~ (if isContext then " ?=>" else " =>")

  private def lambda(tree: Function): Doc =
    lambdaBody(lambdaHead(tree.args), tree.body)

  private def lambdaBody(head: Doc, body: Tree): Doc =
    val doc = blockDoc(body)
    val inline = head ~ " " ~ doc
    if doc.isSingleLine && !body.isInstanceOf[Block] && fits(inline) then inline
    else head.block(doc)

  private def functionType(tree: Function): Doc =
    val arrow = tree match
      case tree: FunctionWithMods =>
        if tree.mods.is(Impure) then
          if tree.mods.is(Given) then "?=>" else "=>"
        else if tree.mods.is(Given) then "?->"
        else "->"
      case _ => "->"
    val params = tree.args match
      case arg :: Nil if isSimpleType(arg) => typ(arg)
      case args =>
        Doc("(") ~ commaSep(args.map:
          case param: ValDef =>
            val erased = if param.mods.is(Erased) then "erased " else ""
            Doc(erased + idStr(param, param.name) + ": ") ~ typ(param.tpt)
          case arg => typ(arg)
        ) ~ ")"
    val result = tree.body match
      case CapturesAndResult(refs, res) if arrow.endsWith("->") =>
        Doc(s" $arrow{") ~ commaSep(refs.map(typ)) ~ "} " ~ typ(res)
      case res => Doc(s" $arrow ") ~ typ(res)
    params ~ result

  /** Can `tpt` be the parameter type of a function type without enclosing parentheses? */
  private def isSimpleType(tpt: Tree): Boolean = tpt match
    case _: Ident | _: Select | _: AppliedTypeTree | _: Retains | _: PostfixOp
       | _: SetTypeTree | _: RefinedTypeTree | _: Annotated | _: InfixOp => true
    case _ => false

  private def interpolated(id: TermName, segments: List[Tree]): Doc =
    val sb = StringBuilder(nameStr(id) + "\"")
    def addString(str: String) =
      for ch <- str do
        sb.append:
          ch match
            case '{' => "{{"
            case '}' => "}}"
            case _ => escaped(ch)
    for segment <- segments do
      segment match
        case Thicket((lit @ Literal(Constant(str: String))) :: e :: Nil) =>
          addString(str)
          sb.append("{").append(noBreaks(expr2str(e))).append("}")
        case Literal(Constant(str: String)) =>
          addString(str)
        case _ =>
    sb.append("\"")
    Doc(sb.toString)

  private def ifDoc(tree: If, keyword: String): Doc =
    val If(cond, thenp, elsep) = tree
    val head = suite(Doc(keyword + " ") ~ prefixExpr(cond), thenp)
    elsep match
      case EmptyTree => head
      case elsep: If if !elsep.isInline && !elsep.thenp.isEmpty =>
        head.over(ifDoc(elsep, "elif"))
      case _ =>
        val elseDoc = suiteExpr("else", elsep)
        val inline = head ~ " " ~ elseDoc
        if head.isSingleLine && elseDoc.isSingleLine && keyword != "elif" && fits(inline) then inline
        else head.over(elseDoc)

  /** A statement-level check `if cond [else elsep]` */
  private def checkDoc(tree: If): Doc =
    val head = Doc("if ") ~ prefixExpr(tree.cond)
    if tree.elsep.isEmpty then head
    else
      val elseDoc = suiteExpr("else", tree.elsep)
      if elseDoc.isSingleLine then head ~ " " ~ elseDoc
      else head.over(elseDoc)

  /** `keyword selector:` followed by the cases. Cases are aligned with
   *  the line that contains `keyword`, except for sub-matches.
   */
  private def matchDoc(keyword: String, selector: Tree, cases: List[CaseDef], casesIndented: Boolean = false): Doc =
    val head = Doc(keyword + " ") ~ prefixExpr(selector) ~ ":"
    val caseDocs = Doc.lines(cases.map(caseDef))
    head.over(if casesIndented then caseDocs.indented else caseDocs)

  private def caseDef(tree: CaseDef): Doc =
    val CaseDef(_, guard, body) = tree
    val head = Doc("case ") ~ pat(tree.pat)
      ~ (if guard.isEmpty then Doc("") else Doc(" if ") ~ prefixExpr(guard))
    body match
      case body: SubMatch =>
        head ~ " if " ~ matchDoc("match", body.selector, body.cases, casesIndented = true)
      case _ =>
        suite(head, body)

  private def typeCaseDef(tree: CaseDef): Doc =
    val CaseDef(pat, _, body) = tree
    Doc("case ") ~ inMode(pattern = true, tpe = true)(expr(pat)) ~ ": " ~ typ(body)

end MagicPrinter

object MagicPrinter:

  /** Should `tree` be printed in Magic syntax? */
  def isMagic(tree: Trees.Tree[?])(using Context): Boolean =
    !tree.hasType && tree.source.ext.isMagic

  /** The maximal length of a line, not counting indentation */
  private val MaxLineWidth = 100

  /** Keywords that are represented as operator names in trees */
  private val keywordOps = Set("and", "or", "not", "in", "is")

  private val keywordNames: Set[String] =
    Tokens.alphaKeywords.toList.map(Tokens.tokenString(_).nn).toSet

  /** A sequence of lines, with indentation levels relative to the first line.
   *  Docs are trees that are flattened into lines only when rendered, so that
   *  combining and indenting docs takes constant time. Each node caches the
   *  properties of its last line that are needed for further combinations.
   */
  sealed abstract class Doc:
    import Doc.*

    def isSingleLine: Boolean

    /** The indentation level of the last line, 0 if that line is raw */
    def lastIndent: Int

    /** Is the last line raw, i.e. printed without indentation? */
    def lastIsRaw: Boolean

    /** The length of the last line, not counting indentation */
    def lastWidth: Int

    def isEmpty: Boolean = isSingleLine && lastWidth == 0

    /** The text of a single-line doc. Multi-line docs are joined with `; `. */
    def text: String = flatten.map(_.text).mkString("; ")

    /** Append `that` to the last line of this doc */
    def ~ (that: Doc): Doc = Beside(this, that)

    def ~ (that: String): Doc = this ~ Doc(that)

    def over(that: Doc): Doc = Above(this, that)

    /** `body` on the following lines, indented relative to the last line of this doc */
    def block(body: Doc): Doc = Above(this, Shift(lastIndent + 1, body))

    def indented: Doc = Shift(1, this)

    def render: Vector[String] =
      flatten.map: line =>
        if line.isRaw then line.text.toString
        else if line.text.isEmpty then ""
        else "    " * line.indent + line.text

    private def flatten: Vector[OutLine] =
      val buf = collection.mutable.ArrayBuffer[OutLine]()
      def recur(doc: Doc, shift: Int, join: Boolean): Unit = doc match
        case Single(str, isRaw) =>
          if join then buf.last.text ++= str
          else buf += OutLine(if isRaw then 0 else shift, isRaw, StringBuilder(str))
        case Above(top, bottom) =>
          recur(top, shift, join)
          recur(bottom, shift, join = false)
        case Beside(left, right) =>
          recur(left, shift, join)
          recur(right, shift + left.lastIndent, join = true)
        case Shift(n, doc) =>
          recur(doc, shift + n, join)
      recur(this, 0, join = false)
      buf.toVector
  end Doc

  object Doc:
    def apply(str: String): Doc = Single(str, isRaw = false)

    /** A line that is printed as is, without indentation */
    def raw(str: String): Doc = Single(str, isRaw = true)

    def lines(docs: List[Doc]): Doc =
      val nonEmpty = docs.filterNot(_.isEmpty)
      if nonEmpty.isEmpty then Doc("") else nonEmpty.reduceLeft(_.over(_))

    def blank: Doc = Doc("")

    private case class Single(str: String, isRaw: Boolean) extends Doc:
      def isSingleLine = true
      def lastIndent = 0
      def lastIsRaw = isRaw
      def lastWidth = str.length

    private case class Above(top: Doc, bottom: Doc) extends Doc:
      def isSingleLine = false
      val lastIndent = bottom.lastIndent
      val lastIsRaw = bottom.lastIsRaw
      val lastWidth = bottom.lastWidth

    /** The first line of `right` appended to the last line of `left`. The other lines
     *  of `right` are indented relative to the last line of `left`.
     */
    private case class Beside(left: Doc, right: Doc) extends Doc:
      val isSingleLine = left.isSingleLine && right.isSingleLine
      val lastIsRaw = if right.isSingleLine then left.lastIsRaw else right.lastIsRaw
      val lastIndent =
        if right.isSingleLine then left.lastIndent
        else if right.lastIsRaw then 0
        else left.lastIndent + right.lastIndent
      val lastWidth =
        if right.isSingleLine then left.lastWidth + right.lastWidth else right.lastWidth

    private case class Shift(n: Int, doc: Doc) extends Doc:
      def isSingleLine = doc.isSingleLine
      def lastIsRaw = doc.lastIsRaw
      val lastIndent = if doc.lastIsRaw then 0 else n + doc.lastIndent
      def lastWidth = doc.lastWidth

    /** A line of rendered output, with an absolute indentation level */
    private class OutLine(val indent: Int, val isRaw: Boolean, val text: StringBuilder)
  end Doc

end MagicPrinter
