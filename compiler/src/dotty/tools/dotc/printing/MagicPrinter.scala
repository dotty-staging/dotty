package dotty.tools
package dotc
package printing

import core.*
import Contexts.*, Flags.*, Names.*, NameOps.*, StdNames.*, Constants.*
import NameKinds.WildcardParamName
import Comments.Comment
import ast.{Trees, untpd}
import untpd.*
import Texts.*
import util.Chars
import config.Feature
import magic.Tokens
import Trees.Backquoted
import Doc.NoEnd

/** A printer for untyped trees that come from Magic (`.mc`) sources. Trees are
 *  printed in Magic syntax, in a form that parses back to the same trees.
 *
 *  Since newlines and indentation are significant in Magic, the printer lays out
 *  lines itself instead of relying on the line breaking of `Text`. A tree is first
 *  converted to a `Doc`, which describes lines with indentation levels, and then
 *  to a `Vertical` text whose elements are single lines.
 *
 *  If `fromScala` is set, the trees come from a Scala source and are translated
 *  to Magic syntax. Scala trees that differ from the corresponding Magic trees,
 *  such as `PrefixOp(!, t)` or `Typed(t, Ident(_*))`, are printed as their Magic
 *  equivalents, here `not t` and `*t`. Parentheses are added where Magic's
 *  operator precedences differ from Scala's. Constructs without a Magic
 *  equivalent are printed in Scala syntax, enclosed in `{{<` and `>}}`.
 *
 *  `sourceComments` are the comments of the source of the printed trees. They are
 *  printed with the statements and case clauses they precede or follow, and inline
 *  next to the trees inside statements, see `MagicPrinterComments`. Doc comments
 *  that are attached to definitions are printed as docstrings instead.
 */
class MagicPrinter(scalaPrinter: RefinedPrinter, fromScala: Boolean = false,
    sourceComments: List[Comment] = Nil, extensions: MagicPrinter.Extensions = MagicPrinter.Extensions.unknown)
    (using Context)
extends MagicPrinterComments(sourceComments):
  import MagicPrinter.*

  /** Are we printing a pattern? */
  private var inPattern = false

  /** Are we printing the pattern of a `val` or `var` definition? Unlike other
   *  patterns, it may not use `_` as a wildcard type, only `?`.
   */
  private var inDefPattern = false

  /** Are we printing a type? */
  private var inType = false

  /** Are we printing the statements of a block, as opposed to those of a template
   *  or a package? In a block, a simple `val x = e` is printed as `x = e`.
   */
  private var inBlock = false

  /** Are `val`s printed with their keyword even in blocks? This is the case for
   *  blocks inside a line, where `x = e` would be read as a named argument.
   */
  private var keepVals = false

  /** Are we inside a block or the body of an anonymous class, possibly in a class
   *  nested in it? Classes and members defined there are local, so they cannot be
   *  extended or overridden in other compilation units.
   */
  private var inLocalScope = false

  /** Are we printing the constructor or the body of a Scala class or trait that other
   *  compilation units can extend? Its overridable members are printed as `open`.
   */
  private var inExtensibleClass = false

  private def inStats[T](block: Boolean, local: Boolean = false)(op: => T): T =
    val saved = inBlock
    val savedLocal = inLocalScope
    inBlock = block
    if block || local then inLocalScope = true
    try op finally
      inBlock = saved
      inLocalScope = savedLocal

  private def inExtensible[T](extensible: Boolean)(op: => T): T =
    val saved = inExtensibleClass
    inExtensibleClass = extensible
    try op finally inExtensibleClass = saved

  /** The name of the innermost enclosing class or object, or `None` inside an
   *  anonymous class or outside of classes.
   */
  private var enclosingClass: Option[TypeName] = None

  /** The names of all enclosing classes and objects, innermost first */
  private var enclosingClasses: List[TypeName] = Nil

  private def inClass[T](owner: MemberDef | Null)(op: => T): T =
    val saved = enclosingClass
    val savedAll = enclosingClasses
    enclosingClass = if owner == null then None else Some(owner.name.toTypeName)
    if owner != null then enclosingClasses = owner.name.toTypeName :: enclosingClasses
    try op finally
      enclosingClass = saved
      enclosingClasses = savedAll

  /** The Scala self alias `x` of the innermost enclosing class, if it has one.
   *  In a type, `x` is printed as `self`, since `x.type` is the same as `this.type`
   *  there, and the private value `x` that defines the alias in Magic must not
   *  appear in the signatures of public members. This does not apply in
   *  refinements, where `self` would refer to the refinement.
   */
  private var selfAlias: Option[TermName] = None

  /** Can lines be broken to keep them short? This is the case in tail positions
   *  of statements, where nothing follows on the same line.
   */
  private var breaksAllowed = true

  private def noBreaks[T](op: => T): T =
    val saved = breaksAllowed
    breaksAllowed = false
    try op finally breaksAllowed = saved

  private def withBreaks[T](op: => T): T =
    val saved = breaksAllowed
    breaksAllowed = true
    try op finally breaksAllowed = saved

  private def inMode[T](pattern: Boolean, tpe: Boolean)(op: => T): T =
    val savedPattern = inPattern
    val savedType = inType
    inPattern = pattern
    inType = tpe
    try op finally
      inPattern = savedPattern
      inType = savedType

  /** The scopes in the printed Scala tree that define an operator `&&` or `||`
   *  themselves, as pairs of operator name and scope span. Within such a scope
   *  the operator is not translated to `and` or `or`, since this would bypass
   *  a definition such as `extension (s: String) def &&(t: String)`.
   */
  private var logicalOpScopes: List[(Name, util.Spans.Span)] = Nil

  def toText(tree: Tree): Text =
    if fromScala then
      def scopes(stats: List[Tree], span: util.Spans.Span): List[(Name, util.Spans.Span)] =
        stats.flatMap:
          case stat: DefDef if stat.name == nme.ZAND || stat.name == nme.ZOR => (stat.name, span) :: Nil
          case ExtMethods(_, methods) => scopes(methods, span)
          case _ => Nil
      val collect = UntypedDeepFolder[List[(Name, util.Spans.Span)]]: (acc, t) =>
        t match
          case t: Block => scopes(t.stats, t.span) ++ acc
          case t: Template => scopes(t.body, t.span) ++ acc
          case t: PackageDef => scopes(t.stats, t.span) ++ acc
          case _ => acc
      logicalOpScopes = collect(Nil, tree)
    val tree1 = if fromScala then ScalaNormalizer.transform(tree) else tree
    initComments(tree1)
    val doc = tree1 match
      case tree: PackageDef => topLevel(tree)
      case _ => stat(tree)
    val lines = assignComments(tree1, doc).render
    if lines.length == 1 then Str(lines.head)
    else Text.lines(lines.map(Str(_)))

/* ------------- Comments --------------------------------------------------- */

  /** The end of `tree` in the source, or `NoEnd` if it has no span */
  private def endOf(tree: Tree): Int = if tree.span.exists then tree.span.end else NoEnd

  /** Case clauses on separate lines. `end` is the end of the enclosing tree, see `commentedAll`. */
  private def casesDoc(cases: List[CaseDef], end: Int): Doc =
    Doc.lines(commentedAll(cases, end)(caseDef))

/* ------------- Names, literals, modifiers --------------------------------- */

  private def nameStr(tree: NameTree): String =
    if tree.hasAttachment(Trees.Backquoted) then s"`${tree.name}`"
    else if fromScala && tree.name.isEmpty then anonymousGivenName(tree)
    else nameStr(tree.name)

  /** The name of an anonymous given `tree`, invented as in Scala (see `desugar.normalizeName`).
   *  Magic has no anonymous givens.
   */
  private def anonymousGivenName(tree: NameTree): String =
    val impl = tree match
      case ModuleDef(_, impl) => impl
      case TypeDef(_, impl: Template) => impl
      case tree: ValOrDefDef => tree.tpt
      case _ => EmptyTree
    if impl.isEmpty then nameStr(tree.name)
    else nameStr(ast.desugar.inventGivenName(impl))

  private def nameStr(tree: NamedArg): String =
    if tree.hasAttachment(Trees.Backquoted) then s"`${tree.name}`"
    else nameStr(tree.name)

  private def nameStr(name: Name): String =
    if isWildcard(name) then "_"
    else if fromScala && name.isEmpty then "_anonymous_"
    else if isScalaSelf(name) then "_self_"
    else if fromScala && needsBackquotes(name) then s"`$name`"
    else name.toString

  /** Does Scala name `name` need backquotes in Magic? This is the case for keywords
   *  and for names that do not scan as a single identifier. Since `#` starts a comment
   *  in Magic, it is not an operator character. For Scala trees, the `Backquoted`
   *  attachment is not enough, since the Scala parser does not set it for all names
   *  written with backquotes, e.g. not for the names of selections, and since names
   *  that are not keywords in Scala can be keywords in Magic. For Magic trees, the
   *  attachment is set for all backquoted identifiers and selections.
   */
  private def needsBackquotes(name: Name): Boolean =
    val str = name.toString
    def isOp(ch: Char) = Chars.isOperatorPart(ch) && ch != '#'
    def isPlainId =
      val (word, ops) = str.span(Chars.isIdentifierPart)
      Chars.isIdentifierStart(str.head) && (ops.isEmpty || word.endsWith("_") && ops.forall(isOp))
      || str.forall(isOp)
    str.nonEmpty
      && (keywordNames.contains(str) || symbolicKeywordNames.contains(str) || !isPlainId)

  /** Is `name` the Scala identifier `self`? It is printed as `_self_`, since `self`
   *  is a keyword in Magic.
   */
  private def isScalaSelf(name: Name): Boolean =
    fromScala && name.toTermName == nme.self

  private def isWildcard(name: Name) =
    name.is(WildcardParamName) || name == nme.WILDCARD || name == tpnme.WILDCARD

  private def opStr(op: Ident): String = op.name match
    case nme.not_in => "not in"
    case nme.is_not => "is not"
    case name if fromScala => scalaOpStr(op)
    case name if keywordOps.contains(name.toString) && !op.hasAttachment(Trees.Backquoted) =>
      name.toString
    case name => nameStr(op)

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

  /** A character literal `c'x'`, or `c"'"` for a single quote. Braces are doubled
   *  since `c` is an interpolator.
   */
  private def charLiteral(ch: Char): String = ch match
    case '\'' => "c\"'\""
    case '"' => "c'\"'"
    case '{' => "c'{{'"
    case '}' => "c'}}'"
    case _ => s"c'${escaped(ch)}'"

  private def literalStr(const: Constant): String = const.tag match
    case StringTag => quoted(const.stringValue)
    case BooleanTag => if const.booleanValue then "True" else "False"
    case NullTag => "None"
    case UnitTag => "()"
    case FloatTag if fromScala => s"(${const.floatValue}: Float)" // no literal suffixes in Magic
    case LongTag if fromScala && !inPattern && const.longValue.isValidInt =>
      s"(${const.longValue}: Long)" // only variables are typed in patterns
    case CharTag => charLiteral(const.charValue)
    case _ => const.value.toString // a Scala `123L` pattern becomes `123`, as does `4294967296L`

  private def numberStr(digits: String, kind: NumberKind): String = kind match
    case NumberKind.Whole(16) => insertPrefix(digits, "0x")
    case NumberKind.Whole(2) => insertPrefix(digits, "0b")
    case _ => digits

  private def insertPrefix(digits: String, prefix: String) =
    if digits.startsWith("-") then "-" + prefix + digits.drop(1) else prefix + digits

  /** A docstring, as a triple-quoted string if that reproduces the string exactly,
   *  otherwise as a regular string literal. The lines after the first one are
   *  indented to the width of the leading `"""`, plus their own indentation in `str`,
   *  which is relative to the start of the first line. The closing `"""` of a
   *  docstring that spans several lines goes on its own line, aligned with the
   *  opening `"""`.
   */
  private def docstring(str: String): Doc =
    val first :: rest0 = str.split("\n", -1).toList: @unchecked
    val rest = rest0.reverse.dropWhile(_.isBlank).reverse // drop the line of a closing `"""`
    val text = (first :: rest).mkString("\n")
    val trimmable = first.isBlank && rest.nonEmpty
    if text.contains("\"\"\"") || text.contains('\\') || trimmable
       || rest.isEmpty && text.endsWith("\"")
    then Doc(quoted(text))
    else if rest.isEmpty then Doc("\"\"\"" + first + "\"\"\"")
    else
      val restDocs = rest.map: line =>
        if line.isBlank then Doc("") else Doc("   " + line)
      restDocs.foldLeft(Doc("\"\"\"" + first))(_.over(_)).over(Doc("\"\"\""))

  /** The modifiers `mods`. Scala modifiers that Magic lacks are kept in comments if
   *  `inComments` is true. It is false if the caller puts all modifiers in a comment.
   */
  /** The modifiers `mods`, followed by a space if there are any. A Scala `implicit`
   *  modifier is dropped from a parameter whose clause is printed as `(using ...)`, and
   *  becomes `witness` if `isWitness`. Otherwise it goes into a comment.
   */
  private def modsStr(mods: Modifiers, isUsingParam: Boolean = false, inComments: Boolean = true,
      isWitness: Boolean = false, addOpen: Boolean = false): String =
    def commented(str: String) = if inComments then inComment(str) else str
    val annots = mods.annotations.map(annotStr)
    val keywords = mods.mods.flatMap:
      case _: Mod.Private =>
        if mods.privateWithin.isEmpty then Some("private")
        else Some(s"private[${nameStr(mods.privateWithin)}]")
      case _: Mod.Protected =>
        if mods.privateWithin.isEmpty then Some("protected")
        else Some(s"protected[${nameStr(mods.privateWithin)}]")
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
      case _: Mod.Implicit =>
        if isUsingParam && fromScala then None // the parameter clause is printed as `(using ...)`
        else if isWitness && fromScala then Some("witness")
        else Some(commented("implicit"))
      case _: Mod.Abstract => Some(if mods.is(AbsOverride) then commented("abstract") else "abstract")
      case _: Mod.Infix => Some(commented("infix"))
      case _: Mod.Tracked => Some(commented("tracked"))
      case _ => None // `var` and `case` are printed with the definition keyword
    val keywords1 =
      if !addOpen then keywords
      else
        // `open` follows access modifiers, commented modifiers and `override`, and precedes `lazy` and the like
        val (before, after) = keywords.span(kw =>
          kw.startsWith("private") || kw.startsWith("protected") || kw.startsWith("#[") || kw == "override")
        before ++ ("open" :: after)
    (annots ++ keywords1).map(_ + " ").mkString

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
    commaSep(args.map(elemExpr)).text match
      case str => (if using then "(using " else "(") + str + ")"

/* ------------- Statements and definitions -------------------------------- */

  private def topLevel(tree: PackageDef): Doc =
    if fromScala then packageDoc(tree)
    else
      // The package is implied by the location of the source file, so it can only
      // be shown as a comment.
      val stats = tree.stats match
        case (mdef @ ModuleDef(_, impl)) :: Nil if mdef.hasAttachment(TopLevelWrapper) =>
          impl.body
        case stats => stats
      val body = statsDoc(stats)
      if tree.pid.name == nme.EMPTY_PACKAGE then body
      else Doc(s"# package ${qualStr(tree.pid)}").over(body)

  /** A Scala package clause and its statements. Packages are implied by the
   *  location of Magic source files, so package clauses are commented out.
   */
  private def packageDoc(tree: PackageDef): Doc =
    val body = statsDoc(tree.stats, endOf(tree))
    if tree.pid.name == nme.EMPTY_PACKAGE then body
    else Doc(s"# package ${qualStr(tree.pid)}").over(body)

  /** Statements on separate lines. Multi-line definitions are separated by blank lines.
   *  `end` is the end of the enclosing tree, see `commentedAll`.
   */
  /** The statements `stats` on separate lines. Statements that are on the same
   *  line in the source are printed on the same line, separated by `;`, if possible.
   *  Consecutive imports or exports are always on separate lines. Several statements are never printed on a single line, since a sequence of
   *  statements in an expression must be laid out like a block. Each reference of a
   *  `uses` clause is a statement of its own. Consecutive references are printed as
   *  one `uses` clause if they fit on a line.
   */
  /** Is `sel` the selector `captureChecking` or `separationChecking` of a Scala import
   *  from `language.experimental`? Such selectors are dropped, since capture checking
   *  and separation checking are always on in Magic.
   */
  private def isCaptureCheckingSelector(imp: Import, sel: ImportSelector): Boolean =
    fromScala
    && (sel.imported.name == nme.captureChecking || sel.imported.name == nme.separationChecking)
    && languageImport(imp.expr).contains(nme.experimental)

  /** Is `tree` a Scala import of only `captureChecking` and `separationChecking`
   *  from `language.experimental`?
   */
  private def isCaptureCheckingImport(tree: Tree): Boolean = tree match
    case imp: Import => imp.selectors.forall(isCaptureCheckingSelector(imp, _))
    case _ => false

  private def statsDoc(stats: List[Tree], end: Int = NoEnd): Doc =
    val stats1 = stats.filterNot(stat => stat.isEmpty || isCaptureCheckingImport(stat))
    val docs = commentedAll(stats1, end)(stat)
    def layout(joinLines: Boolean): Doc =
      var result: Doc | Null = null
      var prevIsMultiLineDef = false
      var prev: Tree = EmptyTree
      var prevDoc = Doc("")
      for (t, stDoc) <- stats1.zip(docs) do
        val isUse = t.isInstanceOf[UseRef]
        val doc = if isUse then Doc("uses ") ~ stDoc else stDoc
        val isMultiLineDef = isDefinition(t) && !doc.isSingleLine
        result =
          if result == null then doc
          else if isUse && prev.isInstanceOf[UseRef] && !hasOwnLineCommentBefore(t)
              && fits(result.nn ~ ", " ~ stDoc)
          then result.nn ~ ", " ~ stDoc
          else if isMultiLineDef || prevIsMultiLineDef then result.nn.over(Doc.blank).over(doc)
          else if joinLines && prevDoc.isSingleLine && doc.isSingleLine && !endsInInlineSuite(prev)
              && !(isImport(prev) && isImport(t)) && isOnSameLine(prev, t) && fits(result.nn ~ "; " ~ doc)
          then result.nn ~ "; " ~ doc
          else result.nn.over(doc)
        prevIsMultiLineDef = isMultiLineDef
        prev = t
        prevDoc = doc
      if result == null then Doc("") else result.nn
    val joined = layout(joinLines = true)
    if joined.isSingleLine && stats1.length > 1 then layout(joinLines = false) else joined

  private def isImport(t: Tree) = t.isInstanceOf[ImportOrExport]

  /** Does the source have statement `t` on the line where the statement `prev` before it ends? */
  private def isOnSameLine(prev: Tree, t: Tree): Boolean =
    prev.span.exists && !prev.span.isSynthetic && t.span.exists && !t.span.isSynthetic
    && continuesLine(t.span.start, t.span.end)

  /** Does `tree`, printed on a single line, end in a suite after `:`? A suite on a
   *  line extends over the following statements separated by `;`.
   */
  private def endsInInlineSuite(tree: Tree): Boolean = tree match
    case _: If | _: Match | _: CaseDef | _: WhileDo | _: ForDo | _: ForYield
        | _: Try | _: ParsedTry | _: TryExcept | _: With | _: Block => true
    case PostfixIf(_, _, elsep) => endsInInlineSuite(elsep)
    case tree: ValOrDefDef => endsInInlineSuite(tree.rhs)
    case tree: PatDef => endsInInlineSuite(tree.rhs)
    case tree: TypeDef => endsInInlineSuite(tree.rhs)
    case Assign(_, rhs) => endsInInlineSuite(rhs)
    case Function(_, body) => endsInInlineSuite(body)
    case Return(expr, _) => endsInInlineSuite(expr)
    case Throw(expr) => endsInInlineSuite(expr)
    case InfixOp(_, _, right) => endsInInlineSuite(right)
    case PrefixOp(_, od) => endsInInlineSuite(od)
    case _: MatchTypeTree | _: TypeBoundsTree => true
    case _ => false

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
          case Some(comment) if !hasLeadingDoc(tree) =>
            doc.over(docstring(commentStr(comment)))
          case _ => doc
        if tree.hasEndMarker then withDoc.over(Doc(s"end ${nameStr(tree)}"))
        else withDoc
      case _ => doc
  end stat

  private def statCore(tree: Tree): Doc = tree match
    case tree: MemberDef if fromScala && !isTranslatableDef(tree) => untranslatable(tree)
    case tree: PackageDef if fromScala => packageDoc(tree)
    case tree: ValDef => valDef(tree)
    case tree: DefDef => defDef(tree)
    case tree: TypeDef => typeDef(tree)
    case tree: ModuleDef => moduleDef(tree)
    case tree: PatDef => patDef(tree)
    case tree: ExtMethods => extMethods(tree)
    case tree: Import =>
      importDoc("import", tree.expr, magicSelectors(tree).filterNot(isCaptureCheckingSelector(tree, _)))
    case tree: Export =>
      // Magic exports always have the form `from p export ...`, so there is
      // no translation for Scala's `export a as b`, where `a` is an identifier.
      if tree.expr.isEmpty then untranslatable(tree)
      else importDoc("export", tree.expr, magicSelectors(tree))
    case Derive(qualids) => Doc("derive ") ~ commaSep(qualids.map(typ))
    case Parens(t) if fromScala && !isAscription(t) =>
      // Parentheses are not needed around a statement, and in Magic, an
      // expression that spans several lines cannot be in parentheses
      val doc = expr(t)
      if doc.isSingleLine then anchored(tree, Doc("(") ~ doc ~ ")") else doc
    case _ => expr(tree)

  /** Does the right-hand side `rhs` of a definition span several lines? In Scala,
   *  this means that `rhs` is not on the line of the definition in the source. In
   *  Magic, a block is taken to do so, since it keeps a leading docstring of the source.
   */
  private def isMultiLineBody(rhs: Tree): Boolean =
    isMultiLineInSource(rhs :: Nil).getOrElse:
      !fromScala && rhs.isInstanceOf[Block] || !blockDoc(rhs).isSingleLine

  /** In a translation from Scala, are the `trees` not on the line where the code
   *  before them ends? None if this is not known.
   */
  private def isMultiLineInSource(trees: List[Tree]): Option[Boolean] =
    val spanned = trees.filter(t => t.span.exists && !t.span.isSynthetic)
    if fromScala && spanned.nonEmpty then
      Some(!continuesLine(spanned.map(_.span.start).min, spanned.map(_.span.end).max))
    else None

  /** Is the docstring of `tree` printed as the first statement of its body? */
  private def hasLeadingDoc(tree: MemberDef): Boolean = tree.hasAttachment(LeadingDocKey)

  /** The docstring of `tree` as the first statement of its body, if the body spans
   *  several lines. Otherwise, the docstring follows the definition, see `stat`.
   */
  private def leadingDoc(tree: MemberDef, multiLineBody: => Boolean): List[Doc] =
    tree.rawComment match
      case Some(comment) if !tree.mods.isAllOf(EnumCase) && multiLineBody =>
        tree.putAttachment(LeadingDocKey, ())
        docstring(commentStr(comment)) :: Nil
      case _ =>
        tree.removeAttachment(LeadingDocKey)
        Nil

  /** The text of a docstring, where the lines after the first one are indented
   *  relative to the start of the first line. Scaladoc comments are stripped of
   *  their delimiters and leading asterisks, so that the text keeps its columns when
   *  the opening delimiter becomes `"""` and the ` * ` at the start of a line becomes
   *  three spaces. A triple-quoted Magic docstring is stripped of its indentation
   *  in the source.
   */
  private def commentStr(comment: Comments.Comment): String =
    if fromScala && comment.raw.startsWith("/**") then
      val first :: rest =
        comment.raw.stripPrefix("/**").stripSuffix("*/").split("\n").toList
          .map(_.stripTrailing.nn): @unchecked
      val rest1 = rest.map: line =>
        val text = line.dropWhile(Chars.isWhitespace)
        if text.startsWith("* ") then text.drop(2)
        else if text.startsWith("*") then text.drop(1)
        else text
      val lines = (if first.isBlank then "" else first) :: rest1
      lines.dropWhile(_.isEmpty).reverse.dropWhile(_.isEmpty).reverse.mkString("\n")
    else if !fromScala && isTripleQuoted(comment) then
      val margin = sourceColumn(comment.span.start) + 3
      val first :: rest = comment.raw.split("\n", -1).toList: @unchecked
      (first :: rest.map(line => line.drop(line.takeWhile(_ == ' ').length min margin)))
        .mkString("\n")
    else comment.raw

  private def valDef(tree: ValDef): Doc =
    val ValDef(name, tpt, _) = tree
    val mods = tree.mods
    if name == nme.self && mods.flags.isEmpty && tree.rhs.isEmpty
        && !isInferred(tpt) && !tree.hasAttachment(Backquoted)
        && (!fromScala || tree.hasAttachment(SelfDefKey))
    then
      Doc("val self: ") ~ typ(tpt)
    else
      val isSimple = mods.isAllOf(PrivateLocal) && !mods.is(Mutable)
        && !mods.mods.exists(_.isInstanceOf[Mod.Private])
      val keyword =
        if mods.is(Mutable) then "var "
        else if isSimple || isSimpleLocal(tree) then ""
        else if isConstantFinalVal(tree) then "inline val "
        else "val "
      // `final val x = 1L` becomes `inline val x: Long = 1`, since Magic has no literal suffixes
      val (tpt1, rhs1) = tree.rhs match
        case rhs @ Literal(const) if keyword == "inline val " && isLongOrFloatLiteral(rhs) =>
          given util.SourceFile = tree.source
          if const.tag == LongTag then
            (Ident(tpnme.Long), Number(const.longValue.toString, NumberKind.Whole(10)))
          else (Ident(tpnme.Float), Number(const.floatValue.toString, NumberKind.Decimal))
        case rhs => (tpt, rhs)
      val addOpen = keyword == "val " && needsOpenMember(tree.name, mods, hasRhs = !tree.rhs.isEmpty)
      val head = typedOpt(Doc(modsStr(mods, isWitness = true, addOpen = addOpen) + keyword + nameStr(tree)), tpt1)
      if rhs1.isEmpty then head
      else rhs1 match
        case Ident(nme.WILDCARD) if fromScala && mods.is(Mutable) =>
          head ~ s" := ${inBraces("_")}" // default initialization
        case rhs =>
          rhsDoc(head, if mods.is(Mutable) then ":=" else "=", rhs, leadingDoc(tree, isMultiLineBody(rhs)))

  /** Is `tree` a Scala `final val` that likely has a constant type? Magic has no
   *  `final`; it is printed as an `inline val`, which also has a constant type.
   *  A `final val` qualifies if it is not a parameter or an override, has an inferred
   *  or literal type, and its right-hand side looks like a constant expression, or
   *  if it has an inferred type and its right-hand side is a Long or Float literal.
   *  In Magic, `inline val x: Long = 1` narrows the type of `x` to the constant type.
   */
  private def isConstantFinalVal(tree: ValDef): Boolean =
    fromScala && tree.mods.is(Final) && !tree.mods.isOneOf(Param | ParamAccessor | Override)
    && (isInferred(tree.tpt) && isLongOrFloatLiteral(tree.rhs)
        || (isInferred(tree.tpt) || tree.tpt.isInstanceOf[SingletonTypeTree] || tree.tpt.isInstanceOf[Literal])
           && isConstantLike(tree.rhs))

  private def isLongOrFloatLiteral(tree: Tree): Boolean = tree match
    case Literal(const) => const.tag == LongTag || const.tag == FloatTag
    case _ => false

  /** Could `tree` be a constant expression? This is the case for literals, references,
   *  and operations on them, but not for calls, which might have side effects. Float
   *  literals and Long literals in the Int range are excluded, since they are printed
   *  as ascriptions such as `(1: Long)`, which are not constant. Larger Long literals
   *  are printed as plain numbers, which Magic types as Long constants. A selection
   *  on a literal, such as `"Int".N`, is a call and therefore not constant.
   */
  private def isConstantLike(tree: Tree): Boolean = tree match
    case Literal(const) => const.tag match
      case LongTag => !const.longValue.isValidInt
      case FloatTag => false
      case _ => true
    case _: Number | _: Ident => true
    case Select(qual, _) => !isLiteral(qual) && isConstantLike(qual)
    case InfixOp(l, _, r) => isConstantLike(l) && isConstantLike(r)
    case PrefixOp(_, od) => isConstantLike(od)
    case Parens(t) => isConstantLike(t)
    case _ => false

  /** Is `tree` a literal, possibly in parentheses? */
  private def isLiteral(tree: Tree): Boolean = tree match
    case _: Literal | _: Number => true
    case Parens(t) => isLiteral(t)
    case _ => false

  /** Is `tree` a `val x = e` in a block that can be written `x = e`? This requires
   *  a name that is an alphanumeric identifier, no modifiers or annotations, and no type.
   */
  private def isSimpleLocal(tree: ValDef): Boolean =
    val mods = tree.mods
    inBlock && !keepVals && mods.flags.isEmpty && mods.mods.isEmpty && mods.annotations.isEmpty
    && isInferred(tree.tpt) && !tree.rhs.isEmpty
    && tree.name != nme.WILDCARD && Chars.isIdentifierStart(tree.name.firstCodePoint.toChar)
    && !nameStr(tree).startsWith("`")

  /** `prefix: tpt`, or just `prefix` if `tpt` is missing */
  private def typedOpt(prefix: Doc, tpt: Tree): Doc =
    if isInferred(tpt) then prefix else ascribed(prefix) ~ typ(tpt)

  /** Is `tpt` a missing type? */
  private def isInferred(tpt: Tree) = tpt.isEmpty || tpt.isInstanceOf[TypeTree]

  private def defDef(tree: DefDef): Doc =
    val DefDef(name, paramss, tpt, _) = tree
    if fromScala && tree.mods.is(Implicit) && !isWitnessDef(tree) then
      if isConversionDef(tree) then conversionWitness(tree)
      else untranslatable(tree)
    else
      val head = typedOpt(
        Doc(modsStr(tree.mods, isWitness = isWitnessDef(tree),
              addOpen = name != nme.CONSTRUCTOR && needsOpenMember(name, tree.mods, hasRhs = !tree.rhs.isEmpty))
            + "def " + nameStr(tree)) ~ paramssDoc(paramss), tpt)
      if tree.rhs.isEmpty then head
      else rhsDoc(head, "=", tree.rhs, leadingDoc(tree, isMultiLineBody(tree.rhs)))

  /** Can `tree`, if it is an implicit method, be a `witness def`? This is the case if its
   *  term parameters are all implicit. Other implicit methods are implicit conversions.
   */
  private def isWitnessDef(tree: DefDef): Boolean = tree.paramss.forall:
    case (vparam: ValDef) :: _ => vparam.mods.isOneOf(GivenOrImplicit)
    case Nil => false
    case _ => true // type parameters

  /** Is `tree`, an implicit method that is not a witness def, an implicit conversion
   *  that can be a witness object? Its first term parameter clause must have a single
   *  explicit parameter, and all later term parameter clauses must be implicit.
   *  It must not override another definition, since an object cannot override a method.
   */
  private def isConversionDef(tree: DefDef): Boolean =
    tree.paramss.dropWhile(_.headOption.exists(_.isInstanceOf[TypeDef])) match
      case ((vparam: ValDef) :: Nil) :: rest =>
        !vparam.mods.isOneOf(GivenOrImplicit)
        && !tree.mods.is(Override)
        && rest.forall:
          case (vparam: ValDef) :: _ => vparam.mods.isOneOf(GivenOrImplicit)
          case _ => false
      case _ => false

  /** A Scala implicit conversion
   *
   *      implicit def c[Ts](x: A)(implicit ...): B = rhs
   *
   *  becomes a witness object
   *
   *      witness object c extends ImplicitConversion:
   *          def apply[Ts](x: A)(using ...): B = rhs
   *
   *  The object keeps the access modifiers, annotations and docstring, and the
   *  `apply` method keeps `inline` and `transparent`.
   */
  private def conversionWitness(tree: DefDef): Doc =
    def isMethodMod(mod: Mod) = mod.isInstanceOf[Mod.Inline] || mod.isInstanceOf[Mod.Transparent]
    val objMods = tree.mods.withMods(tree.mods.mods.filterNot(isMethodMod))
    // `Final`, which is not printed, keeps the method from becoming `open` in an open class
    val applyMods = Modifiers(tree.mods.flags & (Inline | Transparent) | Final, mods = tree.mods.mods.filter(isMethodMod))
    val applyDef = cpy.DefDef(tree)(name = nme.apply).withMods(applyMods)
    applyDef.removeAttachment(Trees.DocComment)
    val head = Doc(modsStr(objMods, isWitness = true) + "object " + nameStr(tree) + " extends ImplicitConversion")
    colon(head).block(Doc.lines(leadingDoc(tree, multiLineBody = true) :+ defDef(applyDef)))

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
          val doc = termParamsDoc(vparams, isClass, isCaseClass && isFirst)
          // Scala adds an empty parameter list before a leading `implicit` clause of a
          // class, but not before a `using` clause, which the `implicit` clause becomes
          val addEmpty = fromScala && isClass && isFirst
            && vparams.nonEmpty && vparams.head.mods.is(Implicit)
          if addEmpty then Doc("()") ~ doc else doc,
      sep = "")

  private def termParamsDoc(vparams: List[ValDef], isClass: Boolean, isFirstCaseClause: Boolean): Doc =
    // A Scala `(implicit ...)` clause is translated to a `(using ...)` clause
    val isUsing = vparams.nonEmpty && vparams.head.mods.isOneOf(if fromScala then GivenOrImplicit else Given)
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
    val default = if param.rhs.isEmpty then Doc("") else Doc(" = ") ~ prefixExpr(param.rhs)
    val name = nameStr(param)
    val addOpen = keyword == "val " && needsOpenMember(param.name, mods, hasRhs = true)
    anchored(param,
      ascribed(Doc(modsStr(mods, isUsingParam = true, addOpen = addOpen) + keyword + name))
        ~ typ(param.tpt) ~ default)

  /** A type parameter. Magic allows variances only for parameters of classes. */
  private def typeParam(tparam: TypeDef, varianceOK: Boolean = true): Doc =
    if fromScala && (tparam.rhs.isInstanceOf[LambdaTypeTree] || isWildcard(tparam.name)) then
      untranslatable(tparam) // F[_] or _
    else anchored(tparam, typeParamCore(tparam, varianceOK || !fromScala))

  private def typeParamCore(tparam: TypeDef, varianceOK: Boolean): Doc =
    val mods = tparam.mods
    val variance =
      if mods.is(Covariant) then "+"
      else if mods.is(Contravariant) then "-"
      else ""
    val hat = if tparam.hasAttachment(Trees.CaptureVar) then "^" else ""
    val varianceStr = if varianceOK || variance.isEmpty then variance else inComment(variance)
    Doc(modsStr(mods) + varianceStr + nameStr(tparam) + hat) ~ boundsDoc(tparam.rhs)

  private def boundsDoc(rhs: Tree): Doc = rhs match
    case TypeBoundsTree(lo, hi, alias) =>
      val loDoc = if lo.isEmpty then Doc("") else Doc(" >: ") ~ typ(lo)
      val hiDoc = if hi.isEmpty then Doc("") else Doc(" <: ") ~ typ(hi)
      loDoc ~ hiDoc ~ (if alias.isEmpty then Doc("") else Doc(" = ") ~ typ(alias))
    case ContextBounds(bounds, cxBounds) =>
      val cbs = cxBounds.map:
        case bounds @ ContextBoundTypeTree(tycon, _, ownName) =>
          val asStr =
            if ownName.isEmpty then ""
            else if bounds.hasAttachment(Backquoted) then s" as `$ownName`"
            else s" as ${nameStr(ownName)}"
          typ(tycon) ~ asStr
        case cb => typ(cb)
      ascribed(boundsDoc(bounds)) ~ (if cbs.length == 1 then cbs.head else Doc("(") ~ commaSep(cbs) ~ ")")
    case _ => Doc("")

  /** Is a definition with modifiers `mods` visible in other compilation units? This is
   *  not the case for private and local definitions, and for definitions that are
   *  `private[C]` for an enclosing class or object `C`.
   */
  private def isVisibleElsewhere(mods: Modifiers): Boolean =
    !inLocalScope
    && !(mods.is(Private) && mods.privateWithin.isEmpty)
    && !(!mods.privateWithin.isEmpty && enclosingClasses.contains(mods.privateWithin))

  /** Can the Scala class or trait with modifiers `mods` be extended in other compilation
   *  units? This is the case if it is visible there and is not final or sealed. Enums
   *  cannot be extended, and case classes are sealed in Magic unless they are `open`.
   */
  private def isExtensibleElsewhere(mods: Modifiers): Boolean =
    fromScala && !mods.isOneOf(Enum | Final | Sealed) && (!mods.is(Case) || mods.is(Open))
    && isVisibleElsewhere(mods)

  /** Should the Scala class `tree` be printed as `open`? A Scala class can be extended
   *  in other compilation units unless it is final or sealed, whereas Magic requires
   *  such a class to be `open` (see `Namer`). Traits and abstract classes need no `open`,
   *  and neither do classes that `extensions` tells are not extended elsewhere.
   */
  private def needsOpen(tree: TypeDef): Boolean =
    isExtensibleElsewhere(tree.mods) && !tree.mods.isOneOf(Trait | Open | Abstract)
    && extensions.isExtendedElsewhere(tree.name.toString)

  /** Should the Scala member `name` with modifiers `mods` be printed as `open`? Magic
   *  requires a concrete val or method to be `open` if it is overridden in another
   *  compilation unit (see `RefChecks`). This applies to the members of classes and traits
   *  that other units can extend, unless the member is final, private, inline, mutable,
   *  or a given or implicit, which are rarely overridden, or `extensions` tells that it
   *  is not overridden elsewhere.
   */
  private def needsOpenMember(name: Name, mods: Modifiers, hasRhs: Boolean): Boolean =
    inExtensibleClass && !inBlock && hasRhs
    && !mods.isOneOf(Final | Open | Inline | Given | Implicit | Mutable | Deferred)
    && isVisibleElsewhere(mods)
    && extensions.isOverriddenElsewhere(name.toString)

  private def typeDef(tree: TypeDef): Doc = tree.rhs match
    case impl: Template =>
      if tree.mods.isAllOf(EnumCase) then enumCase(tree, impl, tree.mods)
      else if fromScala && tree.mods.is(Implicit) then untranslatable(tree) // an implicit class
      else
        val keyword =
          if tree.mods.is(Trait) then "trait "
          else if tree.mods.is(Enum) then "enum "
          else if tree.mods.is(Case) then "case class "
          else "class "
        val openStr = if needsOpen(tree) then "open " else ""
        val constr = inExtensible(isExtensibleElsewhere(tree.mods))(constrDoc(impl.constr, tree.mods.is(Case)))
        templateDoc(
          Doc(modsStr(tree.mods) + openStr + keyword + nameStr(tree)) ~ constr,
          impl, tree, endOf(tree))
    case rhs =>
      val hat = if tree.hasAttachment(Trees.CaptureVar) then "^" else ""
      val head = Doc(modsStr(tree.mods) + "type " + nameStr(tree) + hat)
      val (tparams, body) = rhs match
        case LambdaTypeTree(tparams, body) => (tparams, body)
        case _ => (Nil, rhs)
      val headWithParams =
        if tparams.isEmpty then head
        else head ~ "[" ~ commaSep(tparams.map(typeParam(_, varianceOK = false))) ~ "]"
      // The right-hand side stays on the first line, since a type cannot start
      // on an indented line
      body match
        case _: TypeBoundsTree | _: ContextBounds => headWithParams ~ boundsDoc(body)
        case MatchTypeTree(bound, _, _) if !bound.isEmpty =>
          headWithParams ~ " <: " ~ typ(bound) ~ " = " ~ typ(body)
        case _ => headWithParams ~ " = " ~ typ(body)

  /** The type and value parameters of a class. Magic constructors take no modifiers,
   *  so the modifiers of a Scala constructor are kept in a comment.
   */
  private def constrDoc(constr: DefDef, isCaseClass: Boolean): Doc =
    val mods =
      val str = modsStr(constr.mods, inComments = false).trim
      if str.isEmpty then str else inComment(str)
    val (tparams, vparamss) = constr.paramss.span:
      case (_: TypeDef) :: _ => true
      case _ => false
    paramssDoc(tparams)
      ~ (if mods.isEmpty then "" else " " + mods.trim + (if vparamss.isEmpty then "" else " "))
      ~ paramssDoc(vparamss, isClass = true, isCaseClass)

  /** The template `impl` of the definition `owner`, which follows `head`, the
   *  definition up to its parents. The docstring of `owner` is printed at the start
   *  of the body if the body spans several lines.
   */
  private def templateDoc(head: Doc, impl: Template, owner: MemberDef | Null = null, end: Int = NoEnd): Doc =
    val parents =
      if impl.parents.isEmpty then Doc("")
      else Doc(" extends ") ~ noBreaks(commaSep(impl.parents.map(parentDoc)))
    moduleDoc(head ~ parents, impl, owner, end)

  /** `head`, followed by `:` and the module body of `impl` if it is not empty. If
   *  `owner` is given, its docstring is printed at the start of the body if the body
   *  spans several lines. In a translation from Scala, the parts of the template
   *  that are statements in Magic become statements at the start of the body: a
   *  `derives` clause becomes a `derive` statement, a `uses` clause a `uses` statement,
   *  and a self alias `x: T =>` becomes `val self: T` followed by
   *  `private val x: {self} = self`.
   */
  /** The template `impl` with the given `head`. If `isNew`, it is the template of
   *  an anonymous class.
   */
  private def moduleDoc(head: Doc, impl: Template, owner: MemberDef | Null, end: Int, isNew: Boolean = false): Doc =
    val scalaStats =
      if !fromScala then Nil
      else
        given util.SourceFile = impl.source
        val (uses, derived) = impl.derived.partition(_.isInstanceOf[UseRef])
        val derive = if derived.isEmpty then Nil else Derive(derived) :: Nil
        val self = impl.self
        val selfDef =
          if self.isEmpty || isInferred(self.tpt) then Nil
          else ValDef(nme.self, self.tpt, EmptyTree).withAttachment(SelfDefKey, ()) :: Nil
        val selfAlias =
          if self.isEmpty || self.name == nme.WILDCARD then Nil
          else ValDef(self.name, SingletonTypeTree(This(EmptyTypeIdent)), This(EmptyTypeIdent))
            .withMods(Modifiers(Private, mods = Mod.Private() :: Nil)) :: Nil
        derive ++ uses ++ selfDef ++ selfAlias
    val body = scalaStats ++ impl.body.filterNot(_.isEmpty)
    val extensible = owner match
      case owner: TypeDef => isExtensibleElsewhere(owner.mods)
      case _ => false // objects, anonymous classes, and enum cases
    val savedAlias = selfAlias
    selfAlias =
      if !fromScala || impl.self.isEmpty || impl.self.name == nme.WILDCARD then None
      else Some(impl.self.name)
    val bodyDoc =
      try inClass(owner)(inExtensible(extensible)(inStats(block = false, local = isNew)(statsDoc(body, end))))
      finally selfAlias = savedAlias
    val leading =
      if owner == null then Nil
      else leadingDoc(owner, isMultiLineInSource(body).getOrElse(!bodyDoc.isSingleLine))
    if body.isEmpty && leading.isEmpty then
      // Scala's `new C {}` creates an anonymous class, but Magic's `new C` does not.
      // Scala's `new {}` stays `new AnyRef`, which can also be written inside a line.
      if isNew && fromScala && impl.parents.nonEmpty then colon(head).block(Doc("pass"))
      else head
    else colon(head).block(Doc.lines(leading :+ bodyDoc))

  private def parentDoc(parent: Tree): Doc = parent match
    case Apply(fn, args) =>
      parentDoc(fn) ~ argsDoc(args, isUsing(parent))
    case Select(New(tpt), nme.CONSTRUCTOR) => typ(tpt)
    case Annotated(arg, annot) => parentDoc(arg) ~ " " ~ annotStr(annot)
    case _: InfixOp => Doc("(") ~ typ(parent) ~ ")" // a parent must be a simple type
    case _ => typ(parent)

  private def moduleDef(tree: ModuleDef): Doc =
    if tree.mods.isAllOf(EnumCase) then enumCase(tree, tree.impl, tree.mods)
    else
      val keyword = if tree.mods.is(Case) then "case object " else "object "
      templateDoc(Doc(modsStr(tree.mods, isWitness = true) + keyword + nameStr(tree)), tree.impl, tree, endOf(tree))

  private def enumCase(cas: NameTree, impl: Template, mods: Modifiers): Doc =
    val constr =
      if impl.constr.paramss.isEmpty && impl.constr.mods.flags.isEmpty then Doc("")
      else constrDoc(impl.constr, isCaseClass = true)
    templateDoc(Doc(modsStr(mods) + "case " + nameStr(cas)) ~ constr, impl, end = endOf(cas))

  private def patDef(tree: PatDef): Doc =
    val PatDef(mods, pats, tpt, rhs) = tree
    if mods.isAllOf(EnumCase) then
      Doc(modsStr(mods) + "case ") ~ commaSep(pats.map(expr))
    else
      val keyword = if mods.is(Mutable) then "var " else "val "
      if pats.length > 1 then
        // Scala's `val x, y: T = e` is `val x: T = e; val y: T = e`
        Doc.lines(pats.map:
          case id: Ident =>
            valDef(ValDef(id.name.asTermName, tpt, rhs)(using tree.source).withMods(mods))
          case p =>
            patDef(PatDef(mods, p :: Nil, tpt, rhs)(using tree.source)))
      else
        val head = Doc(modsStr(mods) + keyword) ~ defPat(pats.head)
        rhsDoc(head, if mods.is(Mutable) then ":=" else "=", rhs)

  private def extMethods(tree: ExtMethods): Doc =
    val head = Doc("extension ") ~ paramssDoc(tree.paramss)
    tree.methods match
      case meth :: Nil =>
        val methDoc = stat(meth)
        if methDoc.isSingleLine then head ~ " " ~ methDoc
        else colon(head).block(methDoc)
      case meths =>
        colon(head).block(inStats(block = false)(statsDoc(meths, endOf(tree))))

  /** The selectors of an import or export. Scala's given selectors `given` and
   *  `given T` all become a single `witness *` selector, which comes last, after
   *  a wildcard `*` if there is one. Magic has no typed witness selectors, so
   *  `given T` imports all witnesses, not just those of type `T`.
   */
  private def magicSelectors(tree: ImportOrExport): List[ImportSelector] =
    val selectors = tree.selectors
    if fromScala && selectors.exists(_.isGiven) then
      given util.SourceFile = tree.source
      val (givens, others) = selectors.partition(_.isGiven)
      val (wildcards, named) = others.partition(_.isWildcard)
      named ++ wildcards :+ ImportSelector(Ident(nme.EMPTY).withSpan(givens.head.imported.span))
    else selectors

  private def importDoc(keyword: String, expr: Tree, selectors: List[ImportSelector]): Doc =
    def renamingStr(sel: ImportSelector) =
      if sel.renamed.isEmpty then "" else s" as ${expr2str(sel.renamed)}"
    def selectorStr(sel: ImportSelector) =
      if sel.isGiven then "witness *"
      else if sel.imported.name == nme.WILDCARD then "*"
      else nameStr(sel.imported) + renamingStr(sel)
    val isImport = keyword == "import"
    val source = if isImport && fromScala then importSourceStr(expr) else qualStr(expr)
    selectors match
      case sel :: Nil if isImport && expr.isEmpty => // `import a [as b]`
        Doc(s"$keyword ${selectorStr(sel)}")
      case sel :: Nil
      if isImport && sel.imported.name != nme.WILDCARD && !sel.renamed.isEmpty && isQualId(expr)
          && !source.startsWith(".") =>
        // `import p.x as y`. Without a renaming, `import p.x` is printed as
        // `from p import x`, which means the same in Magic and Python.
        Doc(s"$keyword $source.${selectorStr(sel)}")
      case _ =>
        Doc(s"from $source $keyword ${selectors.map(selectorStr).mkString(", ")}")

  /** The source of a Scala import. Scala resolves an import qualifier in scope, like a
   *  relative Magic source `.p`, whereas Magic resolves `p` from the root. So a Scala
   *  import becomes relative, except that `_root_.p` becomes `p`, and that qualifiers
   *  starting with the standard root packages `scala`, `java` and `javax` stay absolute,
   *  since they are rarely shadowed.
   */
  private def importSourceStr(expr: Tree): String = expr match
    case expr @ Select(Ident(nme.ROOTPKG), _) => nameStr(expr)
    case expr @ Select(qual, _) => importSourceStr(qual) + "." + nameStr(expr)
    case expr @ Ident(name) =>
      if name == nme.scala || name.toString == "java" || name.toString == "javax" then nameStr(expr)
      else "." + nameStr(expr)
    case _ => qualStr(expr)

  private def expr2str(t: Tree): String = expr(t).text

  /** Is `t` a qualified identifier `id {'.' id}`, as required after `import`? */
  private def isQualId(t: Tree): Boolean = t match
    case Ident(_) => true
    case Select(qual, _) => isQualId(qual)
    case _ => false

  /** A path that might be relative, i.e. start with `Select(EmptyTree, _)` */
  private def qualStr(t: Tree): String = t match
    case t @ Select(qual, name) =>
      (if qual.isEmpty then "" else qualStr(qual)) + "." + nameStr(t)
    case _ => expr2str(t)

/* ------------- Suites and blocks ------------------------------------------ */

  /** The statements of a block, or the expression itself if `tree` is not a block */
  private def blockDoc(tree: Tree, leading: List[Doc] = Nil): Doc =
    tree match
      case Block(stats, expr) =>
        Doc.lines(leading :+ inStats(block = true)(statsDoc(stats :+ expr, endOf(tree))))
      case Match(EmptyTree, cases) =>
        Doc.lines(leading :+ casesDoc(cases, endOf(tree)))
      case _ =>
        Doc.lines(leading :+ stat(tree))

  /** Is `tree` printed on separate lines like a block? */
  private def isBlockLike(tree: Tree): Boolean = tree match
    case (_: Block) | Match(EmptyTree, _) => true
    case _ => false

  /** `prefix sep body`, where `body` goes on its own indented lines if it does not
   *  fit on a single line.
   */
  private def rhsDoc(prefix: Doc, sep: String, body: Tree, leading: List[Doc] = Nil): Doc =
    if !isBlockLike(body) && hasOwnLineCommentBefore(body) then
      layoutRhs(prefix, sep, Doc.lines(leading :+ statsDoc(body :: Nil)), isBlock = true)
    else layoutRhs(prefix, sep, blockDoc(body, leading), isBlockLike(body))

  private def layoutRhs(prefix: Doc, sep: String, doc: Doc, isBlock: Boolean): Doc =
    if endsInSuite(prefix) then
      // After a type that ends in a suite, such as a match type, `sep` starts a new line
      val inline = Doc(s"$sep ") ~ doc
      prefix.over:
        if doc.isSingleLine && !isBlock && fits(inline) then inline
        else Doc(sep).block(doc)
    else
      val inline = prefix ~ s" $sep " ~ doc
      if doc.isSingleLine && !isBlock && fits(inline) then inline
      else (prefix ~ s" $sep").block(doc)

  /** `prefix: body`. A body that is preceded by a comment on its own line is printed
   *  as a statement on the next line, which receives the comment.
   */
  private def suite(prefix: Doc, body: Tree): Doc =
    if !isBlockLike(body) && hasOwnLineCommentBefore(body) then
      return colon(prefix).block(statsDoc(body :: Nil))
    val doc = blockDoc(body)
    val inline = colon(prefix) ~ " " ~ doc
    if doc.isSingleLine && !isBlockLike(body) && fits(inline) then inline
    else colon(prefix).block(doc)

  /** Does the last line of `doc` fit within the maximal line width?
   *  Always true if lines cannot be broken.
   */
  private def fits(doc: Doc): Boolean =
    !breaksAllowed || doc.lastWidth <= MaxLineWidth

/* ------------- Expressions, patterns, and types --------------------------- */

  private def commaSep(docs: List[Doc], sep: String = ", "): Doc =
    if docs.isEmpty then Doc("")
    else docs.reduceLeft((a, b) => a ~ sep ~ b)

  /** `(args)`. An argument that spans several lines ends in an indented suite.
   *  The remaining arguments or the closing parenthesis follow on the next line:
   *
   *      f(key, local:
   *          val y = g(key)
   *          y + 1
   *      , other)
   */
  private def argsDoc(args: List[Tree], using: Boolean): Doc = noBreaks:
    var doc = Doc(if using then "(using " else "(")
    for (arg, i) <- args.zipWithIndex do
      val sep = if i == 0 then "" else ", "
      doc =
        if endsInSuite(doc) then doc.over(Doc(sep) ~ argDoc(arg))
        else doc ~ sep ~ argDoc(arg)
    if endsInSuite(doc) then doc.over(Doc(")")) else doc ~ ")"

  /** An argument in parentheses. A Scala lambda that spans several lines is
   *  printed with its body as a suite, and other Scala arguments that span
   *  several lines are wrapped in `local:`, except for the values of named
   *  arguments, which follow `name =` on indented lines.
   */
  private def argDoc(arg: Tree): Doc = arg match
    case arg @ NamedArg(_, value @ Match(EmptyTree, _)) if !inPattern && !inType =>
      Doc(nameStr(arg) + " = local:").block(blockDoc(value)) // a partial function
    case Match(EmptyTree, _) if !inPattern && !inType =>
      Doc("local:").block(blockDoc(arg))
    case arg @ NamedArg(_, value) if fromScala && !inPattern && !inType =>
      val prefix = nameStr(arg) + " ="
      val doc = elemExprCore(value)
      if doc.isSingleLine && !hasStats(value) then Doc(prefix + " ") ~ doc
      else multiLineArgDoc(value, doc, Doc(prefix + " "), t => Doc(prefix).block(blockDoc(t)))
    case _ =>
      val doc = elemExprCore(arg)
      if doc.isSingleLine && !hasStats(arg) || !fromScala || inPattern || inType then doc
      else multiLineArgDoc(arg, doc)

  /** `prefix arg` for a Scala argument `arg` other than a named argument, whose printed
   *  form `doc` spans several lines. `block` prints `arg` as a block that ends in
   *  a suite.
   */
  private def multiLineArgDoc(arg: Tree, doc: Doc, prefix: Doc = Doc(""),
      block: Tree => Doc = localDoc): Doc =
    arg match
      case Function(_, body) if !arg.isInstanceOf[WildcardFunction]
          && (endsInSuite(doc) || isMultiLineCall(body, blockDoc(body))) => prefix ~ doc
      case _: Apply if !endsInSuite(doc) => prefix ~ doc // a call with one argument per line
      case New(_: Template) if endsInSuite(doc) => prefix ~ doc // `new C:` and a template body
      case tree @ Match(selector, cases) if !selector.isEmpty => // `match x:` with indented cases
        prefix ~ matchDoc(if tree.isInline then "inline match" else "match", selector, cases,
          endOf(tree), casesIndented = true)
      case _: Typed | _: Bind | _: Annotated => untranslatable(arg)
      case _ => block(arg)

  private def typ(tree: Tree): Doc = inMode(pattern = inPattern, tpe = true)(noBreaks(expr(tree)))

  /** A pattern, or an expression that is followed by more text on the same line */
  private def pat(tree: Tree): Doc =
    val tree1 = if fromScala then bindKeywordVars(tree) else tree
    inMode(pattern = true, tpe = false)(noBreaks(expr(tree1)))

  /** The pattern of a `val` or `var` definition */
  private def defPat(tree: Tree): Doc =
    val saved = inDefPattern
    inDefPattern = true
    try pat(tree) finally inDefPattern = saved

  /** Rewrites pattern variables whose names are keywords in Magic, such as `from`,
   *  to binds of `_`. A backquoted name in a pattern is a stable identifier, so
   *  `` case Pour(`from`, to) `` would not bind `from`, but `` case Pour(_ as `from`, to) ``
   *  does. A typed variable `from: T` becomes `` (_: T) as `from` ``. An operand of an
   *  infix pattern is parenthesized, as in `` (_ as `from`) :: rest ``.
   */
  private def bindKeywordVars(tree: Tree): Tree =
    given util.SourceFile = tree.source
    def isKeywordVar(id: Ident) =
      untpd.isVarPattern(id) && !isWildcard(id.name) && !isScalaSelf(id.name) && needsBackquotes(id.name)
    def wildcard(span: util.Spans.Span) = Ident(nme.WILDCARD).withSpan(span)
    def operand(t: Tree) = bindKeywordVars(t) match
      case t1: Bind if t1 ne t => Parens(t1).withSpan(t1.span)
      case t1 => t1
    tree match
      case id: Ident if isKeywordVar(id) =>
        Bind(id.name, wildcard(id.span)).withSpan(id.span)
      case tree @ Typed(id: Ident, tpt) if isKeywordVar(id) =>
        Bind(id.name, Parens(cpy.Typed(tree)(wildcard(id.span), tpt)).withSpan(tree.span)).withSpan(tree.span)
      case tree @ Apply(fn, args) => cpy.Apply(tree)(fn, args.mapConserve(bindKeywordVars))
      case tree @ Bind(name, body) => cpy.Bind(tree)(name, bindKeywordVars(body))
      case tree @ Alternative(alts) => cpy.Alternative(tree)(alts.mapConserve(bindKeywordVars))
      case tree @ Parens(t) => cpy.Parens(tree)(bindKeywordVars(t))
      case tree @ Tuple(ts) => cpy.Tuple(tree)(ts.mapConserve(bindKeywordVars))
      case tree @ InfixOp(l, op, r) => cpy.InfixOp(tree)(operand(l), op, operand(r))
      case _ => tree

  private def prefixExpr(tree: Tree): Doc = singleLine(tree, noBreaks(expr(tree)))

  /** `qual` followed by `sel`. If `qual` is a call that spans several lines, ending in
   *  a suite, `sel` goes on a continuation line at the indentation of `qual`:
   *
   *      xs.collect:
   *          case (x: Int): x
   *      .toSet
   */
  private def selectDoc(qual: Tree, sel: String): Doc =
    val qual1 = qual match
      case Parens(t @ New(_: Template)) if fromScala => t // `(new C { ... }).f`
      case _ => qual
    val qualDoc = noBreaks(expr(qual1))
    if fromScala && !isCall(qual1) && !qualDoc.isSingleLine then
      // a block or another multi-line tree is a `local:` suite, followed by `.f`
      val inner = qual1 match
        case Parens(t) => t
        case _ => qual1
      inner match
        case InterpolatedString(id, _) if isRawString(id) => qualDoc ~ sel // a multi-line `r` string
        case _: InterpolatedString | _: Literal | Match(EmptyTree, _) => untranslatable(qual1)
        case _ if isAscription(inner) => untranslatable(qual1)
        case _ => localDoc(inner).over(Doc(sel))
    else if endsInSuite(qualDoc) then qualDoc.over(Doc(sel))
    else if isNewWithoutArgs(qual1) then Doc("(") ~ qualDoc ~ ")" ~ sel // not `new C.f`
    else qualDoc ~ sel

  /** Is `tree` printed as `new C`, which a selection `.f` would continue as the type `C.f`?
   *  This is the case for a Scala `new C` or `new C()`, but not for `new C(x)`.
   */
  private def isNewWithoutArgs(tree: Tree): Boolean = tree match
    case _: New => true
    case Apply(fn, Nil) => isNewSelect(fn)
    case _ => false

  /** `fn`, followed on the same line by arguments or type arguments */
  private def funDoc(fn: Tree): Doc =
    val doc = callDoc(fn)
    if endsInSuite(doc) then singleLine(fn, doc) else doc

  /** `tree`, which is continued by a selection or arguments. If `tree` is a call,
   *  it can span several lines.
   */
  private def callDoc(tree: Tree): Doc =
    val doc = noBreaks(expr(tree))
    if isCall(tree) then doc else singleLine(tree, doc)

  /** Is `tree` a call, a selection, or an instance creation with a template body,
   *  after which a continuation line `.f` is a selection on `tree`? After other trees
   *  that span several lines, such as blocks, it would be a selection on their
   *  last expression.
   */
  private def isCall(tree: Tree): Boolean = tree match
    case Apply(fn, _) => !isNewSelect(fn)
    case Select(qual, _) => !qual.isEmpty
    case _: TypeApply => true
    case New(_: Template) => true
    case _ => false

  /** Does `doc` end in an indented suite? Otherwise, it ends in a line at its
   *  own indentation, which can be continued.
   */
  private def endsInSuite(doc: Doc): Boolean = doc.lastIndent > 0

  /** `doc`, the printed `tree`, in a position where Magic expects a single line.
   *  A multi-line Scala tree, such as a block in parentheses, has no Magic equivalent.
   */
  private def singleLine(tree: Tree, doc: Doc): Doc =
    if fromScala && !doc.isSingleLine then untranslatable(tree)
    else if fromScala && hasStats(tree) then
      // A block inside a line keeps the `val`s of its statements
      val saved = keepVals
      keepVals = true
      try noBreaks(expr(tree)) finally keepVals = saved
    else doc

  /** Is `tree` a block with statements? Even if it is printed on a single line, it
   *  should not appear inside a line, where `x = e` would be read as a named argument.
   */
  private def hasStats(tree: Tree): Boolean = tree match
    case Block(stats, _) => stats.nonEmpty
    case Parens(t) => hasStats(t)
    case _ => false

  /** `doc:`. A text that ends in an operator character, such as `???` or `-`,
   *  is separated from the colon, since Magic would read the two as one operator.
   */
  private def colon(doc: Doc): Doc =
    val text = doc.text
    val continuesId = // `x_:` is a single identifier
      text.lastOption.exists(Chars.isOperatorPart)
      || text.endsWith("_") && text.length > 1 && Chars.isIdentifierPart(text(text.length - 2))
    if continuesId then doc ~ " :" else doc ~ ":"

  private def expr(tree: Tree): Doc = anchored(tree, exprCore(tree))

  private def exprCore(tree: Tree): Doc = tree match
    case EmptyTree => Doc("")
    case tree: Ident if inType && selfAlias.contains(tree.name) => Doc("self")
    case tree: Ident => Doc(nameStr(tree))
    case _ if fromScala && isScalaOnly(tree) => scalaExpr(tree)
    case tree @ Select(qual, name) if inType && name.isTypeName && !qual.isEmpty && (fromScala || qual.isType) =>
      typeSelectDoc(tree)
    case tree @ Select(qual, name) =>
      if qual.isEmpty then Doc("." + nameStr(tree))
      else selectDoc(qual, "." + nameStr(tree))
    case This(qual) =>
      Doc(if qual.name.isEmpty then "self" else s"self[${nameStr(qual)}]")
    case Super(This(qual), mix)
    if fromScala && !qual.name.isEmpty && !enclosingClass.contains(qual.name.toTypeName) =>
      untranslatable(tree) // `C.super` for an outer class `C`, which Magic cannot express
    case Super(_, mix) => // `C.super` for the innermost enclosing class `C` is `super`
      val mixStr = if mix.name.isEmpty then "" else s"[${nameStr(mix)}]"
      Doc(s"super$mixStr")
    case Literal(const) => Doc(literalStr(const))
    case Number(digits, kind) => Doc(numberStr(digits, kind))
    case tree @ InterpolatedString(id, segments) =>
      if fromScala && isRawString(id) && !isTranslatableRaw(segments) then untranslatable(tree)
      else interpolated(id, segments)
    case tree: Apply => applyDoc(tree)
    case TypeApply(fn, args) => funDoc(fn) ~ "[" ~ commaSep(args.map(typeArg)) ~ "]"
    case AppliedTypeTree(tycon, args) => typ(tycon) ~ "[" ~ commaSep(args.map(typeArg)) ~ "]"
    case Typed(e, tpt) => ascribed(prefixExpr(e)) ~ typ(tpt)
    case tree @ NamedArg(_, arg) => Doc(nameStr(tree) + " = ") ~ elemExpr(arg)
    case Assign(lhs, rhs) => rhsDoc(prefixExpr(lhs), ":=", rhs)
    case tree @ InfixOp(_, op, _) if op.name.isOpAssignmentName => opAssignDoc(tree)
    case InfixOp(left, op, right) => infixDoc(operandDoc(left), op, magicOpPart(op, right))
    case PrefixOp(op, od) =>
      val opText = opStr(op)
      if opText == "not" then notDoc(od)
      else Doc(opText) ~ prefixExpr(od)
    case PostfixOp(od, op) => prefixExpr(od) ~ opStr(op)
    case Parens(t) => Doc("(") ~ noBreaks(elemExpr(t)) ~ ")"
    case Tuple(ts) => noBreaks:
      if inType then
        val elems = ts.map:
          case t @ NamedArg(_, tpt) => ascribed(Doc(nameStr(t))) ~ typ(tpt)
          case t => typ(t)
        Doc("(") ~ commaSep(elems) ~ ")"
      else argsDoc(ts, using = false) // elements can span several lines, like arguments
    case CollectionLiteral(PostfixFor(e, enums) :: Nil, seq) => noBreaks:
      comprehensionDoc(dictItem(e), enums, seq)
    case CollectionLiteral(elems, seq) => noBreaks:
      val (open, close) = if seq then ("[", "]") else ("{", "}")
      Doc(open) ~ commaSep(elems.map(dictItem)) ~ close
    case SeqLiteral(elems, _) => noBreaks:
      Doc("[") ~ commaSep(elems.map(expr)) ~ "]"
    case PostfixFor(e, enums) => noBreaks:
      dictItem(e) ~ " " ~ commaSep(enums.map(enumDoc(_)), " ")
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
    case tree: Block =>
      // A Scala block used as a statement is a scope of its own, as is a `local:` block
      if fromScala then localDoc(tree) else blockDoc(tree)
    case tree: If =>
      if tree.thenp.isEmpty then checkDoc(tree)
      else ifDoc(tree, if tree.isInline then "inline if" else "if")
    case tree: Match =>
      val keyword =
        if tree.isInline then "inline match"
        else "match"
      if tree.selector.isEmpty then casesDoc(tree.cases, endOf(tree))
      else matchDoc(keyword, tree.selector, tree.cases, endOf(tree))
    case WhileDo(cond, body) => suite(condDoc("while", cond), body)
    case ForDo(GenFrom(pat, rhs, checkMode) :: Nil, body) =>
      suite(genFrom(pat, rhs, checkMode), body)
    case TryExcept(body, excepts, finalizer) =>
      val exceptDocs = excepts.map:
        case Except(tpt, id, rhs) =>
          exceptDoc(if tpt.isEmpty then Doc("") else typ(tpt), id, rhs)
      tryDoc(body, exceptDocs, finalizer)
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
        if impl.parents.isEmpty then
          // Scala's `new { body }` takes its parent from the expected type, as Magic's
          // `new:` does. An empty `new {}` stays `new AnyRef`, which can be written inside a line.
          if fromScala && impl.body.isEmpty then Doc(" AnyRef") else Doc("")
        else Doc(" ") ~ noBreaks(commaSep(impl.parents.map(parentDoc)))
      moduleDoc(Doc("new") ~ parents, impl, owner = null, endOf(tree), isNew = true)
    case Annotated(arg, annot) =>
      if inType then prefixExpr(arg) ~ " " ~ annotStr(annot)
      else
        val (base, annots) = annotatedParts(tree)
        ascribed(prefixExpr(base)) ~ annotsStr(annots)
    case As(pat, id) => expr(pat) ~ s" as ${nameStr(id)}"
    case Alternative(alts) => commaSep(alts.map(expr), " | ")
    case tree @ Bind(_, Typed(Ident(nme.WILDCARD), tpt)) => typedBind(tree, tpt)
    case tree @ Bind(name, body) =>
      if name == nme.WILDCARD then expr(body) // `_ @ p`
      else expr(body) ~ s" as ${nameStr(tree)}"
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
    case ByNameTypeTree(tpt) => Doc(if scalaArrowsAreImpure then "=> " else "-> ") ~ typ(tpt)
    case TypeBoundsTree(_, _, _) =>
      Doc(if inPattern && !inDefPattern then "_" else "?") ~ boundsDoc(tree)
    case RefinedTypeTree(prefix, Nil) if fromScala => // Scala's `T {}` or `{}`
      if prefix.isEmpty then Doc("AnyRef") else typ(prefix)
    case RefinedTypeTree(prefix, decls) =>
      val prefixDoc = prefix match
        case Typed(id: Ident, tpt) => ascribed(Doc(nameStr(id))) ~ typ(tpt)
        case EmptyTree if fromScala => Doc("_: AnyRef") // Scala's `{ decls }`
        case tpt => Doc("_: ") ~ typ(tpt)
      // `self` in a refinement refers to the refinement, not to the enclosing class
      val savedAlias = selfAlias
      selfAlias = None
      val declDocs = try decls.map(stat(_)) finally selfAlias = savedAlias
      if declDocs.length == 1 && declDocs.head.isSingleLine then
        Doc("{") ~ prefixDoc ~ " with " ~ declDocs.head ~ "}"
      else
        (Doc("{") ~ prefixDoc ~ " with:").block(Doc.lines(declDocs)).over(Doc("}"))
    case MatchTypeTree(_, selector, cases) =>
      (Doc("match ") ~ typ(selector) ~ ":").block(Doc.lines(cases.map(typeCaseDef)))
    case SingletonTypeTree(ref) => expr(ref)
    case tree: TypeTree => Doc("")
    case Thicket(trees) => commaSep(trees.map(expr))
    case _ =>
      if fromScala then untranslatable(tree)
      else Doc(scalaPrinter.toTextAsScala(tree).mkString(Int.MaxValue))

  /** An element of parentheses or an argument, where ascriptions need no parentheses */
  private def elemExpr(tree: Tree): Doc = singleLine(tree, elemExprCore(tree))

  private def elemExprCore(tree: Tree): Doc = tree match
    case Typed(e, _) if fromScala && inPattern && !isSpread(tree) && !e.isInstanceOf[Ident] =>
      untranslatable(tree) // only variables can be typed in Magic patterns
    case Typed(e, tpt) if fromScala && !isSpread(tree) => ascribed(prefixExpr(beforeColon(e))) ~ typ(tpt)
    case tree @ Bind(_, Typed(Ident(nme.WILDCARD), tpt)) if fromScala && !isSpread(tree) =>
      typedBind(tree, tpt)
    case Annotated(_, _) if fromScala && !inType =>
      val (base, annots) = annotatedParts(tree)
      ascribed(prefixExpr(beforeColon(base))) ~ annotsStr(annots)
    case _ => expr(tree)

  /** The expression `e` and the annotations `a1, ..., an` of an annotated expression
   *  `e: @a1 ... @an`, which is a nesting of `Annotated` trees.
   */
  private def annotatedParts(tree: Tree): (Tree, List[Tree]) = tree match
    case Annotated(arg, annot) =>
      val (base, annots) = annotatedParts(arg)
      (base, annots :+ annot)
    case _ => (tree, Nil)

  private def annotsStr(annots: List[Tree]): String = annots.map(annotStr).mkString(" ")

  /** `x: T`, the pattern `Bind(x, Typed(_, T))` */
  private def typedBind(tree: Bind, tpt: Tree): Doc =
    val mods = if tree.mods.is(Given) then "witness " else ""
    ascribed(Doc(mods + nameStr(tree))) ~ typ(tpt)

  /** `left op right`, where `leftDoc` is the printed left operand, and `opPart`
   *  is `op right`. An operand that spans several lines ends in a suite. An operator
   *  that follows such an operand starts a continuation line at the indentation of
   *  the expression:
   *
   *      a - xs.matchWith:
   *          case c: d
   *      - 3
   *
   *  A logical operator also starts a continuation line if the operation does not
   *  fit on one line.
   */
  private def infixDoc(leftDoc: Doc, op: Ident, opPart: Doc): Doc =
    val inline = leftDoc ~ " " ~ opPart
    val opText = opStr(op)
    val isLogical = opText == "and" || opText == "or"
    if !endsInSuite(leftDoc) && (fits(inline) || !isLogical) then inline
    else leftDoc.over(opPart)

  /** `op right` for an infix operation in Magic. A right operand that would need
   *  parentheses comes from a suite `op: right` in the source.
   */
  private def magicOpPart(op: Ident, right: Tree): Doc =
    val opText = opStr(op)
    val fromSuite =
      isBlockLike(right)
      || (operand(right, infixPrec(op), isLeft = false, op.name.isRightAssocOperatorName) ne right)
    if fromSuite then suite(Doc(opText), right)
    else Doc(s"$opText ") ~ noBreaks(expr(right))

  /** `op right` for a Scala infix operation. A block operand that spans several lines
   *  is a suite after a logical operator, and a `local:` block otherwise.
   */
  private def scalaOpPart(op: Ident, right: Tree): Doc =
    val opText = opStr(op)
    scalaOperand(right) match
      case Left(block) if opText == "and" || opText == "or" =>
        Doc(s"$opText:").block(blockDoc(block))
      case Left(block) => Doc(s"$opText ") ~ localDoc(block)
      case Right(doc) => Doc(s"$opText ") ~ doc

  /** An operand of an infix operation */
  private def operandDoc(tree: Tree): Doc =
    if !fromScala then noBreaks(expr(tree))
    else scalaOperand(tree) match
      case Left(block) => localDoc(block)
      case Right(doc) => doc

  /** A Scala operand that spans several lines as `Left(block)`, if it is a block or if
   *  it needs parentheses, where `block` is printed as the contents of a suite. Any
   *  other operand as `Right(doc)`, where `doc` is the printed operand.
   */
  private def scalaOperand(tree: Tree): Either[Tree, Doc] =
    if inType || inPattern then Right(prefixExpr(tree))
    else tree match
      case Parens(t) if !isAscription(t) =>
        val doc = noBreaks(expr(t))
        if doc.isSingleLine then Right(anchored(tree, Doc("(") ~ doc ~ ")")) else Left(t)
      case Block(stats, _) if stats.nonEmpty => Left(tree)
      case Match(EmptyTree, _) => Right(untranslatable(tree))
      case _ => Right(noBreaks(expr(tree)))

  /** `tree`, which spans several lines, as an expression that ends in a suite: a match
   *  `x match { cases }` as `x.matchWith:` followed by the cases, and other trees as
   *  a `local:` block.
   */
  private def localDoc(tree: Tree): Doc = tree match
    case tree @ Match(selector, cases) if fromScala && !selector.isEmpty && !tree.isInline =>
      given util.SourceFile = tree.source
      val recv = if operandPrec(selector) >= SimplePrec then selector else Parens(selector)
      expr(Apply(Select(recv, nme.matchWith), Match(EmptyTree, cases) :: Nil).withSpan(tree.span))
    case _ => Doc("local:").block(blockDoc(tree))

  private def notDoc(od: Tree): Doc =
    val odDoc = expr(od)
    if odDoc.isSingleLine && !isBlockLike(od) then Doc("not ") ~ odDoc
    else suite(Doc("not"), od)

  /** `except tpt as id: rhs`, or `except: rhs` if `tpt` is empty */
  private def exceptDoc(tpt: Doc, id: NameTree, rhs: Tree): Doc =
    val head =
      if tpt.isEmpty then Doc("except")
      else
        val asStr = if id.name == nme.WILDCARD then "" else s" as ${nameStr(id)}"
        Doc("except ") ~ tpt ~ asStr
    suite(head, rhs)

  private def tryDoc(body: Tree, exceptDocs: List[Doc], finalizer: Tree): Doc =
    val finallyDoc =
      if finalizer.isEmpty then Nil else suite(Doc("finally"), finalizer) :: Nil
    Doc.lines(suite(Doc("try"), body) :: exceptDocs ++ finallyDoc)

  private def typeArg(arg: Tree): Doc = arg match
    case arg @ NamedArg(name, tpt) => Doc(nameStr(arg) + " = ") ~ typ(tpt)
    case _ => typ(arg)

  private def dictItem(item: Tree): Doc = item match
    case Thicket(key :: value :: Nil) => ascribed(expr(key)) ~ expr(value)
    case _ => expr(item)

  private def genFrom(pattern: Tree, rhs: Tree, checkMode: GenCheckMode, multiLine: Boolean = false): Doc =
    val caseStr = if checkMode == GenCheckMode.FilterAlways then "case " else ""
    Doc("for " + caseStr) ~ pat(pattern) ~ " in " ~ enumRhs(generatorRhs(rhs), multiLine)

  private def genAlias(pattern: Tree, rhs: Tree, multiLine: Boolean = false): Doc =
    Doc("for ") ~ pat(pattern) ~ " = " ~ enumRhs(generatorRhs(rhs), multiLine)

  /** The right-hand side of a generator, or a guard. If `multiLine` is set, it can
   *  span several lines, provided it ends in a suite or is a call with one argument
   *  per line. Other trees that span several lines are wrapped in `local:`.
   */
  private def enumRhs(rhs: Tree, multiLine: Boolean): Doc =
    if !multiLine then prefixExpr(rhs)
    else
      val doc = withBreaks(expr(rhs))
      if doc.isSingleLine || endsInSuite(doc) || isMultiLineCall(rhs, doc) then doc
      else if fromScala then
        localDoc(rhs match
          case Parens(t) => t
          case _ => rhs)
      else doc

  /** A list, set, or dictionary comprehension `open elem enums close`. If an
   *  enumerator spans several lines, the element and each enumerator are on lines
   *  of their own, followed by `close`:
   *
   *      [sym
   *      for bc in site.baseClasses
   *      for sym in bc.decls.filter: sym =>
   *          ...
   *      ]
   */
  private def comprehensionDoc(elemDoc: Doc, enums: List[Tree], seq: Boolean): Doc =
    val (open, close) = if seq then ("[", "]") else ("{", "}")
    val enumDocs = enums.map(enumDoc(_, multiLine = true))
    if enumDocs.forall(_.isSingleLine) then Doc(open) ~ elemDoc ~ " " ~ commaSep(enumDocs, " ") ~ close
    else Doc.lines((Doc(open) ~ elemDoc) :: enumDocs ::: Doc(close) :: Nil)

  /** `keyword expr`, or `keyword: block` if `expr` spans several lines */
  private def keywordExpr(keyword: String, e: Tree): Doc =
    val doc = expr(e)
    val inline = Doc(keyword + " ") ~ doc
    if doc.isSingleLine && !isBlockLike(e) && fits(inline) then inline
    else suite(Doc(keyword), e)

  private def applyDoc(tree: Apply): Doc =
    val Apply(fn, args) = tree
    val fnDoc = fn match
      case Select(New(tpt), nme.CONSTRUCTOR) => Doc("new ") ~ typ(tpt)
      case Apply(fn1, args1) if fromScala && isNewSelect(fn1) =>
        // In `new C(...)(...)`, the second argument list follows the closing parenthesis.
        // An empty first argument list is kept, as in `new C()(using x)`.
        val doc = noBreaks(expr(fn))
        if endsInSuite(doc) then untranslatable(fn)
        else if args1.isEmpty then doc ~ "()"
        else doc
      case _: Apply if fromScala =>
        // In `f {...} {...}`, the second argument list follows `.apply` on a
        // continuation line
        val doc = callDoc(fn)
        if endsInSuite(doc) then doc.over(Doc(".apply")) else doc
      case _ => funDoc(fn)
    if args.isEmpty && isNewSelect(fn) then fnDoc
    else
      val inline = fnDoc ~ argsDoc(args, isUsing(tree))
      val canBeSuite = !isUsing(tree) && !inPattern && !inType && !isNewSelect(fn)
      args match
        case arg :: Nil if canBeSuite && isSuiteable(arg) && (isSuiteArg(arg) || !fits(inline)) =>
          arg match
            case Function(params, body) if !arg.isInstanceOf[WildcardFunction] =>
              lambdaBody(colon(fnDoc) ~ " " ~ lambdaHead(params), body, callInline = false)
            case _ =>
              colon(fnDoc).block(blockDoc(arg))
        case arg :: Nil if !fits(inline) && inline.isSingleLine =>
          // A long argument, such as `name = g(a)(b, c)`, spans several lines
          val argDoc1 = withBreaks(argDoc(arg))
          if argDoc1.isSingleLine then inline
          else fnDoc ~ (if isUsing(tree) then "(using " else "(") ~ argDoc1 ~ ")"
        case _ :: _ :: _ if !fits(inline) && inline.isSingleLine =>
          // one argument per line
          val argDocs = args.map(arg => noBreaks(elemExpr(arg)))
          argsPerLine(fnDoc, argDocs, isUsing(tree))
        case _ :: _ :: _ if !inline.isSingleLine && !inPattern && !inType =>
          // Some arguments span several lines. They are printed one per line if none of
          // them ends in a suite, and if an argument other than the last spans several
          // lines or the first line would be too long.
          // Named arguments that span several lines are always printed one per line.
          val argDocs = args.map(arg => noBreaks(argDoc(arg)))
          val multiLineArgs = argDocs.dropWhile(_.isSingleLine)
          val hasMultiLineNamedArg = args.lazyZip(argDocs).exists: (arg, doc) =>
            arg.isInstanceOf[NamedArg] && !doc.isSingleLine
          if hasMultiLineNamedArg
            || !argDocs.exists(endsInSuite) && (multiLineArgs.length > 1 || inline.firstWidth > MaxLineWidth)
          then argsPerLine(fnDoc, argDocs, isUsing(tree))
          else inline
        case _ =>
          inline

  /** `fn(` followed by the arguments on separate lines, separated by `,`, and `)`.
   *  An argument that follows an argument ending in a suite starts with `, `.
   */
  private def argsPerLine(fnDoc: Doc, argDocs: List[Doc], isUsing: Boolean): Doc =
    val open = Doc(if isUsing then "(using" else "(")
    val lines = argDocs.zipWithIndex.map: (doc, i) =>
      val line = if i > 0 && endsInSuite(argDocs(i - 1)) then Doc(", ") ~ doc else doc
      if i < argDocs.length - 1 && !endsInSuite(doc) then line ~ "," else line
    fnDoc ~ open.over(Doc.lines(lines).indented).over(Doc(")"))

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
        Doc(nameStr(param))
      case _ =>
        Doc("(") ~ commaSep(params.map:
          case param: ValDef =>
            val erased = if param.mods.is(Erased) then "erased " else ""
            typedOpt(Doc(erased + nameStr(param)), param.tpt)
          case param => expr(param)
        ) ~ ")"
    paramsDoc ~ (if isContext then " ?=>" else " =>")

  private def lambda(tree: Function): Doc =
    lambdaBody(lambdaHead(tree.args), tree.body)

  /** `head body`, or `head` followed by `body` as a suite. If `callInline` is set,
   *  a call with one argument per line stays on the line of `head`:
   *
   *      x => f(
   *          a = x,
   *          b = 2
   *      )
   */
  private def lambdaBody(head: Doc, body: Tree, callInline: Boolean = true): Doc =
    val doc = blockDoc(body)
    val inline = head ~ " " ~ doc
    if doc.isSingleLine && !isBlockLike(body) && fits(inline) then inline
    else if callInline && isMultiLineCall(body, doc) && inline.firstWidth <= MaxLineWidth then inline
    else head.block(doc)

  /** Is `doc`, the printed `tree`, a call with one argument per line? */
  private def isMultiLineCall(tree: Tree, doc: Doc): Boolean =
    tree.isInstanceOf[Apply] && !doc.isSingleLine && !endsInSuite(doc)

  private def functionType(tree: Function): Doc =
    val arrow = tree match
      case tree: FunctionWithMods =>
        if tree.mods.is(Impure) || scalaArrowsAreImpure then
          if tree.mods.is(Given) then "?=>" else "=>"
        else if tree.mods.is(Given) then "?->"
        else "->"
      case _ => if scalaArrowsAreImpure then "=>" else "->"
    val params = tree.args match
      case arg :: Nil if isSimpleType(arg) => typ(arg)
      case args =>
        Doc("(") ~ commaSep(args.map:
          case param: ValDef =>
            val erased = if param.mods.is(Erased) then "erased " else ""
            ascribed(Doc(erased + nameStr(param))) ~ typ(param.tpt)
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

  /** Is `id` the interpolator of a Magic `r` string or of a Scala `raw` string, which
   *  is printed as an `r` string? The text of `r` strings is printed as is.
   */
  private def isRawString(id: TermName): Boolean = id == nme.r || fromScala && id == nme.raw_

  /** The literal parts of an interpolated string */
  private def stringParts(segments: List[Tree]): List[String] = segments.collect:
    case Thicket(Literal(Constant(str: String)) :: _) => str
    case Literal(Constant(str: String)) => str

  /** Does a Scala `raw` string need to be a triple-quoted `r` string? */
  private def isMultiLineRaw(segments: List[Tree]): Boolean =
    stringParts(segments).exists(_.exists(ch => ch == '"' || ch == '\n'))

  /** Can the Scala `raw` string with the given segments be printed as an `r` string?
   *  Its text is printed as is, so it cannot contain control characters other than
   *  newlines and tabs, nor `"""`. A triple-quoted `r` string must not start with a
   *  blank line, since Magic would then trim the indentation of its lines.
   */
  private def isTranslatableRaw(segments: List[Tree]): Boolean =
    val parts = stringParts(segments)
    val text = parts.mkString
    def startsWithBlankLine =
      val first = parts.headOption.getOrElse("")
      val i = first.indexWhere(ch => !Chars.isWhitespace(ch) || ch == '\n')
      i >= 0 && first(i) == '\n'
    !text.exists(ch => ch != '\n' && ch != '\t' && (ch < ' ' || Character.isISOControl(ch)))
    && !text.contains("\"\"\"")
    && !(isMultiLineRaw(segments) && startsWithBlankLine)

  /** The interpolated string `name"..."`. A splice that spans several lines is laid
   *  out as a doc of its own, so that the text after it continues on the splice's
   *  last line.
   */
  private def interpolated(name: TermName, segments: List[Tree]): Doc =
    val isRaw = isRawString(name)
    val quote = if isRaw && isMultiLineRaw(segments) then "\"\"\"" else "\""
    var doc = Doc((if isRaw then "r" else nameStr(name)) + quote)
    val sb = StringBuilder()
    def addString(str: String) =
      var i = 0
      while i < str.length do
        val ch = str(i)
        sb.append:
          ch match
            case '{' => "{{"
            case '}' => "}}"
            case _ if isRaw => ch.toString
            case '\\' if fromScala && i + 1 < str.length =>
              // Scala keeps escapes in interpolated strings unprocessed
              i += 1
              if str(i) == 's' then " " // Magic has no `\s` escape
              else "\\" + str(i)
            case _ => escaped(ch)
        i += 1
    // Append the text read so far to `doc`. The lines of a multi-line `r` string
    // are printed as they are, without indentation.
    def flushString() =
      val first :: rest = sb.toString.split("\n", -1).toList: @unchecked
      doc = rest.foldLeft(doc ~ first)((d, line) => d.over(Doc.raw(line)))
      sb.clear()
    for segment <- segments do
      segment match
        case Thicket((lit @ Literal(Constant(str: String))) :: e :: Nil) =>
          addString(str)
          flushString()
          doc = doc ~ "{" ~ noBreaks(expr(e)) ~ "}"
        case Literal(Constant(str: String)) =>
          addString(str)
        case _ =>
    sb.append(quote)
    flushString()
    doc

  /** `keyword cond: thenp`, followed by the else part of `tree` if it has one. If it
   *  has one and `thenp` ends in an `if` without `else`, `thenp` is a block on its own
   *  lines, since in `if a: if b: x` followed by `else: y` on the next line, the `else`
   *  would belong to `if b`.
   */
  private def ifDoc(tree: If, keyword: String): Doc =
    val If(cond, thenp, elsep) = tree
    def endsInIfWithoutElse(t: Tree): Boolean = t match
      case If(_, _, EmptyTree) => true
      case If(_, _, e) => endsInIfWithoutElse(e)
      case Parens(t) => endsInIfWithoutElse(t)
      case Block(Nil, e) => endsInIfWithoutElse(e)
      case _ => false
    val head =
      if !elsep.isEmpty && endsInIfWithoutElse(thenp) then
        colon(condDoc(keyword, cond)).block(blockDoc(thenp))
      else suite(condDoc(keyword, cond), thenp)
    elsep match
      case EmptyTree => head
      case elsep: If if !elsep.isInline && !elsep.thenp.isEmpty =>
        head.over(ifDoc(elsep, "else if"))
      case _ =>
        val elseDoc = suite(Doc("else"), elsep)
        val inline = head ~ " " ~ elseDoc
        if head.isSingleLine && elseDoc.isSingleLine && keyword != "else if" && fits(inline) then inline
        else head.over(elseDoc)

  /** `keyword cond`, which is followed by a colon. A condition that spans several
   *  lines is a suite of its own: `keyword:`, followed by the indented condition,
   *  and a line consisting of the colon.
   */
  private def condDoc(keyword: String, cond: Tree): Doc =
    val cond1 = cond match
      case Parens(t) if fromScala && !isAscription(t) => t
      case _ => cond
    if noBreaks(expr(cond1)).isSingleLine then Doc(keyword + " ") ~ noBreaks(prefixExpr(cond))
    else Doc(keyword + ":").block(noBreaks(blockDoc(cond1))).over(Doc(""))

  /** A statement-level check `if cond [else elsep]` */
  private def checkDoc(tree: If): Doc =
    val head = Doc("if ") ~ prefixExpr(tree.cond)
    if tree.elsep.isEmpty then head
    else
      val elseDoc = suite(Doc("else"), tree.elsep)
      if elseDoc.isSingleLine then head ~ " " ~ elseDoc
      else head.over(elseDoc)

  /** `keyword selector:` followed by the cases. Cases are aligned with
   *  the line that contains `keyword`, except for sub-matches.
   */
  private def matchDoc(keyword: String, selector: Tree, cases: List[CaseDef], end: Int,
      casesIndented: Boolean = false): Doc =
    val head = colon(condDoc(keyword, beforeColon(selector)))
    val caseDocs = casesDoc(cases, end)
    head.over(if casesIndented then caseDocs.indented else caseDocs)

  /** A case clause. A guard that spans several lines is a suite after `if`,
   *  followed by `:` and the body on the line after the suite:
   *
   *      case (x: B) if:
   *          atPhase(p):
   *              val y = f(x)
   *              y > 0
   *      : g(x)
   */
  private def caseDef(tree: CaseDef): Doc =
    val CaseDef(_, guard, body) = tree
    val patDoc = Doc("case ") ~ pat(tree.pat)
    val guardDoc = if guard.isEmpty then Doc("") else noBreaks(expr(guard))
    body match
      case body: SubMatch =>
        val head = if guard.isEmpty then patDoc else patDoc ~ " if " ~ singleLine(guard, guardDoc)
        head ~ " if " ~ matchDoc("match", body.selector, body.cases, endOf(body), casesIndented = true)
      case _ if guardDoc.isSingleLine =>
        suite(if guard.isEmpty then patDoc else patDoc ~ " if " ~ guardDoc, body)
      case _ =>
        (patDoc ~ " if:").block(blockDoc(guard)).over(suite(Doc(""), body))

  private def typeCaseDef(tree: CaseDef): Doc =
    val CaseDef(pat, _, body) = tree
    Doc("case ") ~ ascribed(inMode(pattern = true, tpe = true)(expr(pat))) ~ typ(body)

/* ------------- Translation from Scala ------------------------------------- */

  private def inBraces(str: String): String = s"{{<$str>}}"
  private def inComment(str: String): String = s"#[$str]#"

  /** `tree` in Scala syntax, enclosed in `{{<` and `>}}` */
  private def untranslatable(tree: Tree): Doc =
    val lines =
      if tree.span.exists then
        // The original source text, with continuation lines indented relative to the first line
        val source = tree.source
        val start = tree.span.start
        val indent = start - source.startOfLine(start)
        val text = source.textContent.substring(start, tree.span.end).nn
        val ls = text.split("\n").toList
        ls.head :: ls.tail.map(line => line.drop(indent min line.takeWhile(_ == ' ').length))
      else scalaPrinter.toTextAsScala(tree).mkString().split("\n").toList
    val doc =
      if lines.length == 1 then Doc(inBraces(lines.head))
      else
        val docs = Doc("{{<" + lines.head) :: lines.tail.init.map(Doc(_)) ::: Doc(lines.last + ">}}") :: Nil
        docs.reduceLeft(_.over(_))
    if tree.span.exists then verbatim(tree, doc) else doc

  /** Under Scala's default language settings, `=>` is the only function arrow,
   *  which corresponds to an impure `=>` in Magic.
   */
  private def scalaArrowsAreImpure: Boolean = fromScala && !Feature.pureFunsEnabled

  /** Can `tree` be printed as a Magic definition? */
  private def isTranslatableDef(tree: MemberDef): Boolean = tree match
    case tree: DefDef if tree.name == nme.CONSTRUCTOR => false // secondary constructor
    case tree: TypeDef if tree.mods.is(Given) => false // a given class `ScalaNormalizer` kept
    case _ => true

  /** Is `op` the Scala operator `name` (`&&` or `||`) with its standard meaning,
   *  so that it can be translated to `and` or `or`?
   */
  private def isLogicalOp(op: Ident, name: Name): Boolean =
    !inType && op.name == name
    && !logicalOpScopes.exists((n, span) => n == name && span.contains(op.span))

  /** Is `op` the Scala reference comparison `eq` or `ne`, which can be translated
   *  to `is` or `is not`?
   */
  private def isReferenceComparison(op: Ident): Boolean =
    !inType && (op.name == nme.eq || op.name == nme.ne)

  /** A Scala operator. `&&` and `||` become `and` and `or`, unless they are
   *  defined in an enclosing scope, `eq` and `ne` become `is` and `is not`, and
   *  other alphanumeric operators are backquoted.
   */
  private def scalaOpStr(op: Ident): String =
    val name = op.name
    if isLogicalOp(op, nme.ZAND) then "and"
    else if isLogicalOp(op, nme.ZOR) then "or"
    else if isReferenceComparison(op) then
      if name == nme.eq then "is" else "is not"
    else if Chars.isScalaLetter(name.firstCodePoint) then s"`$name`"
    else nameStr(op)

  private def isSpread(tree: Tree): Boolean = tree match
    case Typed(_, Ident(tpnme.WILDCARD_STAR)) => true
    case Bind(_, Typed(Ident(nme.WILDCARD), Ident(tpnme.WILDCARD_STAR))) => true
    case _ => false

  /** Is `tree` a Scala tree that has a different Magic representation? */
  private def isScalaOnly(tree: Tree): Boolean = tree match
    case _: Typed | _: InfixOp | _: PostfixOp | _: ParsedTry | _: ForDo | _: ForYield
       | _: SingletonTypeTree | Match(EmptyTree, _) => true
    case Bind(_, _: Typed) => true
    case Literal(const) =>
      // Long and float literals are translated to `123` and `(1.5: Float)`, which are
      // not the same in literal types. Character literals `c'x'` are not types.
      inType && (const.tag == LongTag || const.tag == FloatTag || const.tag == CharTag)
    case PrefixOp(op, _) => op.name == nme.raw.BANG
    case Annotated(_, annot) => !inType || capturesDoc(annot).isDefined
    case _ => false

  /** The Magic translation of a Scala tree for which `isScalaOnly` is true */
  private def scalaExpr(tree: Tree): Doc = tree match
    case Typed(e, _) if isSpread(tree) =>
      val e1 = if operandPrec(e) < SimplePrec then Parens(e)(using e.source) else e
      Doc("*") ~ prefixExpr(e1)
    case tree: Bind if isSpread(tree) => Doc("*" + nameStr(tree))
    case _: Typed | _: Bind => Doc("(") ~ noBreaks(elemExpr(tree)) ~ ")"
    case Annotated(parent, annot) =>
      if inType then typ(parent) ~ capturesDoc(annot).get
      else Doc("(") ~ noBreaks(elemExpr(tree)) ~ ")"
    case InfixOp(left, op, right) if !inType && op.name == nme.PUREARROW =>
      // `->` is a Magic keyword, so `a -> b` is the pair `(a, b)`, whose elements are
      // printed like arguments. For instance, a partial function becomes a `local:` block.
      expr(Tuple(left :: right :: Nil)(using tree.source).withSpan(tree.span))
    case tree @ InfixOp(_, op, _) if op.name.isOpAssignmentName => opAssignDoc(tree)
    case tree @ InfixOp(left, op, right)
    if !op.name.isOperatorName && !inType && !inPattern && partialFunction(right).isDefined =>
      // `xs collect { case ... }` is `xs.collect:` followed by the cases
      val recv = if operandPrec(left) >= SimplePrec then left else Parens(left)(using left.source)
      val fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
      expr(Apply(fn, partialFunction(right).get :: Nil)(using tree.source).withSpan(tree.span))
    case tree @ InfixOp(left, op, right)
    if !op.name.isOperatorName && !op.name.isRightAssocOperatorName && !inType && !inPattern
        && multiLineLambda(right).isDefined =>
      // `xs map { x => ... }` is `xs.map: x =>` followed by the body. As the operand of
      // an infix call, the lambda would be in a `local:` block, whose type parameter
      // keeps the lambda's result type from being inferred.
      val recv = if operandPrec(left) >= SimplePrec then left else Parens(left)(using left.source)
      val fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
      expr(Apply(fn, multiLineLambda(right).get :: Nil)(using tree.source).withSpan(tree.span))
    case InfixOp(left, op, right @ Tuple(args))
    if isMultiArgTuple(right) && !inType && !inPattern && !op.name.isRightAssocOperatorName =>
      // Scala's `l op (a, b)` passes two arguments, Magic's passes one tuple
      val recv = if operandPrec(left) >= SimplePrec then left else Parens(left)(using left.source)
      val fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
      expr(Apply(fn, args)(using tree.source).withSpan(tree.span))
    case InfixOp(left, op, right) =>
      val prec = infixPrec(op)
      val rightAssoc = op.name.isRightAssocOperatorName
      val left1 = operand(left, prec, isLeft = true, rightAssoc)
      val right1 = operand(if rightAssoc then right else tupleArg(right), prec, isLeft = false, rightAssoc)
      infixDoc(operandDoc(left1), op, scalaOpPart(op, right1))
    case PrefixOp(_, od) => notDoc(od)
    case PostfixOp(od, op) =>
      if inType && op.name.toTermName == nme.raw.STAR then Doc("*") ~ prefixExpr(od) // repeated parameter type
      else if op.name == nme.WILDCARD then prefixExpr(od) // eta-expansion `f _` is implicit
      else
        // `a op b c` is `(a op b).c`
        val od1 = if operandPrec(od) < SimplePrec then Parens(od)(using od.source) else od
        prefixExpr(od1) ~ ("." + nameStr(op))
    case tree @ ParsedTry(body, handler, finalizer) =>
      handler match
        case EmptyTree if !finalizer.isEmpty => tryDoc(body, Nil, finalizer)
        case Match(EmptyTree, cases) =>
          val heads = cases.map(exceptHead)
          if heads.forall(_.isDefined) then
            val exceptDocs = cases.zip(heads).map:
              case (cdef, Some((tpt, id))) => exceptDoc(tpt, id, cdef.body)
              case _ => Doc("")
            tryDoc(body, exceptDocs, finalizer)
          else tryDoc(body, exceptMatch(handler, cases) :: Nil, finalizer)
        case _ => untranslatable(tree)
    case ForDo(enums, body) => forDoDoc(enums, body)
    case ForYield(enums, e) =>
      val elemDoc = noBreaks(expr(e))
      if elemDoc.isSingleLine then comprehensionDoc(elemDoc, enums, seq = true)
      else traverseDoc(tree, enums, e)
    case SingletonTypeTree(ref) => Doc("{") ~ expr(ref) ~ "}"
    case _ => untranslatable(tree)

  /** `tree`, which is followed by a colon, in parentheses if it is a `new`
   *  without a template body, since Magic would read the colon as the start of one.
   */
  private def beforeColon(tree: Tree): Tree =
    def isNew(t: Tree): Boolean = t match
      case Apply(fn, _) => isNew(fn)
      case Select(New(_), nme.CONSTRUCTOR) => true
      case New(_: Template) => true
      case _ => false
    if fromScala && isNew(tree) then Parens(tree)(using tree.source) else tree

  /** The right-hand side of a generator, which is an OrExpr in Magic */
  private def generatorRhs(rhs: Tree): Tree =
    if fromScala && operandPrec(rhs) < OrPrec then Parens(rhs)(using rhs.source) else rhs

  /** `doc: `, as an ascription */
  private def ascribed(doc: Doc): Doc = colon(doc) ~ " "

  /** A type selection `qual.T` or type projection `Q#T`. Magic writes a type
   *  projection as `(_: Q).T` and has no type paths that start with `self`.
   *  A selection `self.T` is printed as `T`.
   */
  private def typeSelectDoc(tree: Select): Doc =
    val Select(qual, name) = tree
    if qual.isType then
      val qual1 = qual match
        case Parens(t) => t // any type can follow `(_:`
        case _ => qual
      Doc("(_: ") ~ noBreaks(typ(qual1)) ~ ")." ~ nameStr(tree)
    else
      val qualDoc = prefixExpr(qual)
      val qualStr = qualDoc.text
      if qualStr == "self" then Doc(nameStr(tree))
      else qualDoc ~ ("." + nameStr(tree))

  /** The Magic precedence of a Scala infix operator, where higher binds tighter */
  private def infixPrec(opId: Ident): Int =
    val op = opId.name
    if inType then magic.Parsers.precedence(op)
    else if isLogicalOp(opId, nme.ZOR) then OrPrec
    else if isLogicalOp(opId, nme.ZAND) then AndPrec
    else if Tokens.symbolicCompareOperatorNames.contains(op.toTermName) then ComparisonPrec
    else if isReferenceComparison(opId) then ComparisonPrec
    else if op.isOpAssignmentName then LowestPrec
    else magic.Parsers.precedence(op)

  /** The Magic precedence of a Scala operand */
  private def operandPrec(tree: Tree): Int = tree match
    case InfixOp(_, op, _) => infixPrec(op)
    case PrefixOp(op, _) => if op.name == nme.raw.BANG then NotPrec else PrefixPrec
    case Block(Nil, e) => operandPrec(e)
    case _: Function | _: If | _: Match | _: ParsedTry | _: WhileDo | _: ForDo
       | _: Throw | _: Return | _: Assign | _: Block => LowestPrec
    case _ => SimplePrec

  /** `tree` as an operand of an infix operator with precedence `prec`, in
   *  parentheses if Magic would otherwise parse it differently. Comparisons
   *  don't nest without parentheses since Magic chains them.
   */
  private def operand(tree: Tree, prec: Int, isLeft: Boolean, rightAssoc: Boolean): Tree =
    val p = operandPrec(tree)
    val ok =
      if prec == ComparisonPrec then p > prec
      else if prec == AndPrec || prec == OrPrec || isLeft != rightAssoc then p >= prec
      else p > prec
    if ok then tree else Parens(tree)(using tree.source)

  /** The op-assignment `left op right`. As in Scala, op-assignments nest to the
   *  left, and their operands are TestExprs. A right operand that is not a TestExpr
   *  goes in parentheses, or, if it spans several lines, is printed as
   *
   *      x += local:
   *          ...
   */
  private def opAssignDoc(tree: InfixOp): Doc =
    val InfixOp(left, op, right) = tree
    def isTestExpr(t: Tree) = operandPrec(t) > LowestPrec
    def isOpAssign(t: Tree) = t match
      case InfixOp(_, op, _) => op.name.isOpAssignmentName
      case _ => false
    val left1 =
      if !fromScala || isTestExpr(left) || isOpAssign(left) then left
      else Parens(left)(using left.source)
    val prefix = prefixExpr(left1) ~ s" ${opStr(op)} "
    if !fromScala then prefix ~ expr(right)
    else if isMultiArgTuple(right) || needsBackquotes(op.name) then
      // Scala's `x += (a, b)` passes two arguments, Magic's passes one tuple.
      // A backquoted operator is not an op-assignment in Magic but an infix
      // operator with the precedence of its first character, so `` x `op=` y ``
      // would bind tighter than in Scala.
      val args = right match
        case Tuple(args) if isMultiArgTuple(right) => args
        case _ => right :: Nil
      val recv = if operandPrec(left) >= SimplePrec then left else Parens(left)(using left.source)
      val fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
      expr(Apply(fn, args)(using tree.source).withSpan(tree.span))
    else
      val right1 = right match
        case Parens(t) if !isAscription(t) => t
        case Block(Nil, t) => t
        case _ => right
      val rightDoc = expr(right1)
      if isTestExpr(right1) then prefix ~ rightDoc
      else right1 match
        case Match(EmptyTree, _) => untranslatable(tree)
        case _ if rightDoc.isSingleLine && !isBlockLike(right1) =>
          prefix ~ "(" ~ rightDoc ~ ")"
        case _ => prefix ~ localDoc(right1)

  /** Is `tree` a Scala tuple `(a, b, ...)` that, as the operand of an infix operation,
   *  passes several arguments?
   */
  private def isMultiArgTuple(tree: Tree): Boolean = tree match
    case Tuple(args) => args.length > 1
    case _ => false

  /** The tuple `(a, b)` if `tree` is Scala's `((a, b))`. As the operand of an infix
   *  operation, Magic's `(a, b)` is one tuple argument, as Scala's `((a, b))` is.
   */
  private def tupleArg(tree: Tree): Tree = tree match
    case Parens(t: Tuple) if fromScala => t
    case _ => tree

  /** The partial function literal `{ case ... }` that is `tree`, possibly in parentheses */
  private def partialFunction(tree: Tree): Option[Match] = tree match
    case Parens(t) => partialFunction(t)
    case Block(Nil, t) => partialFunction(t)
    case m @ Match(EmptyTree, _) => Some(m)
    case _ => None

  /** `tree` without parentheses if it is a lambda that spans several lines */
  private def multiLineLambda(tree: Tree): Option[Function] = tree match
    case Parens(t) => multiLineLambda(t)
    case Block(Nil, t) => multiLineLambda(t)
    case fn: Function if !fn.isInstanceOf[WildcardFunction] && !fn.isType && !expr(fn).isSingleLine => Some(fn)
    case _ => None

  /** Is `tree` printed with a colon inside parentheses? */
  private def isAscription(tree: Tree): Boolean = tree match
    case _: Typed | Bind(_, _: Typed) | _: Annotated => true
    case _ => false

  /** The head `except tpt as id` of a Scala catch case as `(tpt, id)`, or None if
   *  the case has no `except` equivalent, such as a case with a guard
   */
  private def exceptHead(cdef: CaseDef): Option[(Doc, NameTree)] =
    val CaseDef(pat, guard, _) = cdef
    def typeTest(alt: Tree): Option[Tree] = alt match
      case Typed(Ident(nme.WILDCARD), tpt) => Some(tpt)
      case _ => None
    def alternatives(alts: List[Tree]): Option[Doc] =
      val tpts = alts.flatMap(typeTest)
      if tpts.length == alts.length then Some(commaSep(tpts.map(typ), " | ")) else None
    if !guard.isEmpty then None
    else pat match
      case Ident(nme.WILDCARD) => Some((Doc(""), Ident(nme.WILDCARD)))
      case id: Ident => Some((Doc("Throwable"), id))
      case Typed(id: Ident, tpt) => Some((typ(tpt), id))
      case bind @ Bind(_, Typed(Ident(nme.WILDCARD), tpt)) => Some((typ(tpt), bind))
      case bind @ Bind(_, Alternative(alts)) => alternatives(alts).map((_, bind))
      case Alternative(alts) => alternatives(alts).map((_, Ident(nme.WILDCARD)))
      case _ => None

  /** The Scala catch cases `cases` of `handler`, some of which have no `except`
   *  equivalent, as a match on the caught exception, which is raised again if no
   *  case matches:
   *
   *      except Throwable as _ex_:
   *          match _ex_:
   *          case NonFatal(ex): ...
   *          case _: raise
   *
   *  If all cases test for the same type `T`, as in `case ex: Exception if p =>`,
   *  the exception caught is a `T` instead of a `Throwable`.
   */
  private def exceptMatch(handler: Tree, cases: List[CaseDef]): Doc =
    given util.SourceFile = handler.source
    val exId = Ident(termName("_ex_"))
    val catchesAll = cases.last match
      case CaseDef(_: Ident, EmptyTree, _) => true
      case _ => false
    val reraise =
      if catchesAll then Nil
      else CaseDef(Ident(nme.WILDCARD), EmptyTree, Throw(EmptyTree)) :: Nil
    def testedType(cdef: CaseDef): Option[String] = cdef.pat match
      case Typed(_: Ident, tpt) => Some(typ(tpt).text)
      case Bind(_, Typed(Ident(nme.WILDCARD), tpt)) => Some(typ(tpt).text)
      case _ => None
    val caught = cases.map(testedType).distinct match
      case Some(tpe) :: Nil => tpe
      case _ => "Throwable"
    exceptDoc(Doc(caught), exId, Match(exId, cases ++ reraise).withSpan(handler.span))

  private def enumDoc(enumerator: Tree, multiLine: Boolean = false): Doc = enumerator match
    case GenFrom(pat, rhs, checkMode) => genFrom(pat, rhs, checkMode, multiLine)
    case GenAlias(pat, rhs) => genAlias(pat, rhs, multiLine)
    case guard => Doc("if ") ~ enumRhs(guard, multiLine)

  /** A Scala `for ... yield elem`, where `elem` spans several lines. The first
   *  generator `p <- xs` becomes a call of `traverse`, and the remaining enumerators
   *  become nested loops and conditionals, as in a `for` loop. `elem` is returned to
   *  the `traverse` call by `yield`:
   *
   *      xs.traverse: x =>
   *          if x > 0:
   *              for y in ys:
   *                  yield:
   *                      ...
   *
   *  A generator with a pattern other than a variable is a suite of cases, and if
   *  the generator filters, an element that does not match yields nothing.
   */
  private def traverseDoc(tree: Tree, enums: List[Tree], elem: Tree): Doc =
    given util.SourceFile = tree.source
    enums match
      case GenFrom(pattern, rhs, checkMode) :: rest =>
        val recv = if operandPrec(rhs) >= SimplePrec then rhs else Parens(rhs)
        val yieldElem = Apply(Ident(termName("yield")), elem :: Nil)
        val body = if rest.isEmpty then yieldElem else ForDo(rest, yieldElem)
        val fn = pattern match
          case Ident(name) => Function(ValDef(name.toTermName, TypeTree(), EmptyTree) :: Nil, body)
          case _ =>
            val default =
              if checkMode == GenCheckMode.FilterAlways then
                CaseDef(Ident(nme.WILDCARD), EmptyTree, Literal(Constant(()))) :: Nil
              else Nil
            Match(EmptyTree, CaseDef(pattern, EmptyTree, body) :: default)
        expr(Apply(Select(recv, termName("traverse")), fn :: Nil).withSpan(tree.span))
      case _ => untranslatable(tree)

  /** The enumerators of a Scala `for` loop as nested loops and conditionals */
  private def forDoDoc(enums: List[Tree], body: Tree): Doc = enums match
    case Nil => blockDoc(body)
    case GenAlias(pattern, rhs) :: rest =>
      (Doc("val ") ~ defPat(pattern) ~ " = " ~ expr(rhs)).over(forDoDoc(rest, body))
    case enumerator :: Nil =>
      suite(enumDoc(enumerator), body)
    case enumerator :: rest =>
      colon(enumDoc(enumerator)).block(forDoDoc(rest, body))

  /** The Magic capture set of a Scala capturing type `T^{refs}` or `T^`
   *  with retains annotation `annot`, or None if `annot` is another annotation.
   */
  private def capturesDoc(annot: Tree): Option[Doc] =
    def refs(tpt: Tree): List[Tree] = tpt match
      case InfixOp(left, _, right) => refs(left) ++ refs(right)
      case AppliedTypeTree(_, left :: right :: Nil) => refs(left) ++ refs(right) // `untpd.makeOrType`
      case SingletonTypeTree(ref) => ref :: Nil
      case _ => Nil // `Nothing` represents the empty set
    annot match
      case Apply(TypeApply(Select(New(_), _), tpt :: Nil), Nil) if annot.hasAttachment(RetainsAnnot) =>
        // the annotation the Scala parser makes for a capture set `^{refs}`
        Some(Doc("^{") ~ commaSep(refs(tpt).map(expr)) ~ "}")
      case Apply(Select(New(Select(_, tpnme.retainsCap)), _), Nil) =>
        Some(Doc("^"))
      case _ =>
        None

end MagicPrinter

object MagicPrinter:

  /** What a translation of a Scala source knows about the other compilation units of
   *  its program: whether the class with a given name is extended in another unit,
   *  and whether a member with a given name is overridden in another unit. Without
   *  knowledge of the other units, both are assumed to be the case.
   */
  case class Extensions(isExtendedElsewhere: String => Boolean, isOverriddenElsewhere: String => Boolean)

  object Extensions:
    val unknown: Extensions = Extensions(_ => true, _ => true)

  /** Marks the `val self: T` that a Scala self type is translated to, so that it is
   *  told apart from a Scala definition of a value named `self`.
   */
  private val SelfDefKey = util.Property.Key[Unit]()

  /** Marks a definition whose docstring is printed at the start of its body */
  private val LeadingDocKey = util.Property.Key[Unit]()

  /** Simplifies Scala trees before they are translated: blocks consisting of
   *  just an expression are replaced by the expression, and empty blocks `{}`
   *  by `()`. A postfix match `e.match { cases }` becomes `e.matchWith({ cases })`.
   *  An instance creation `new A with B { body }` with several parents becomes a block
   *  that defines a local class `_anonymous_` with these parents and body, followed
   *  by `_anonymous_()`. A given class becomes a witness def that creates an
   *  anonymous class, see `givenWitness`.
   */
  private object ScalaNormalizer extends UntypedTreeMap:
    override def transform(tree: Tree)(using Context): Tree = tree match
      case Block(Nil, EmptyTree) => Literal(Constant(()))(using tree.source).withSpan(tree.span)
      case Block(Nil, expr) => transform(expr)
      case tree: TypeDef if tree.mods.is(Given) =>
        givenWitness(tree).map(transform).getOrElse(super.transform(tree))
      case tree @ New(impl: Template) if impl.parents.length > 1 =>
        // `new A with B { body }` becomes a local class `_anonymous_` that is instantiated
        given util.SourceFile = tree.source
        val name = "_anonymous_"
        val cls = TypeDef(typeName(name), transform(impl)).withSpan(tree.span)
        Block(cls :: Nil, Apply(Ident(termName(name)), Nil)).withSpan(tree.span)
      case tree @ Match(selector, cases) if isPostfixMatch(tree) =>
        val src = tree.source
        val fn = Select(selector, nme.matchWith)(using src).withSpan(tree.span.withEnd(tree.span.point))
        val casesFn = Match(EmptyTree, cases)(using src).withSpan(tree.span)
        transform(Apply(fn, casesFn :: Nil)(using src).withSpan(tree.span))
      case tree: WildcardFunction if isInfixMatch(tree.body) || isPair(tree.body) || isAscribedCall(tree.body) =>
        // In `_.f match { cases }`, the placeholder function is the whole match. In Magic,
        // a placeholder in the selector of `match _.f:` would bind only to the selector,
        // so the function becomes a lambda with named parameters, `x => match x.f: cases`.
        // It must stay a match, not become `_.f.matchWith: cases`: Where a partial function
        // is expected, as in `xs.collect(_.f match { cases })`, a lambda whose body is a
        // match is a partial function that is defined where one of the cases matches,
        // but a lambda that calls `matchWith` is defined everywhere. A pair `_.f -> y`
        // becomes a lambda with named parameters as well, since it becomes `(_.f, y)`
        // in Magic, and so does an ascription `f(_): T`, where in Magic the placeholder
        // would bind only to `f(_)`.
        given util.SourceFile = tree.source
        val params = tree.args.asInstanceOf[List[ValDef]]
        transform(withNamedParams(params, tree.body).withSpan(tree.span))
      case _ => super.transform(tree)

    /** A Scala given class
     *
     *      given c[Ts](using ...): B with { ... }
     *
     *  as the witness def that creates an anonymous class
     *
     *      witness def c[Ts](using ...): B = new B:
     *          ...
     *
     *  Magic has no witness classes. What implicit search sees is the declared result
     *  type, so this works only as long as the parent accounts for the body. That rules
     *  out `AnyRef`, which declares none of the members the body defines, and parents
     *  that cannot be instantiated. The result is `None` for a given class that has to
     *  stay one, which `isTranslatableDef` then rejects.
     */
    private def givenWitness(tree: TypeDef)(using Context): Option[DefDef] = tree.rhs match
      case impl: Template =>
        impl.parents match
          case parent :: Nil if !isAnyRefParent(parent) && isClassParent(parent) =>
            given util.SourceFile = tree.source
            val templ = cpy.Template(impl)(constr = emptyConstructor, parents = parent :: Nil)
            val rhs = New(templ).withSpan(impl.span)
            val ddef = DefDef(tree.name.toTermName, impl.constr.paramss, parentType(parent), rhs)
            Some(ddef.withMods(tree.mods).withSpan(tree.span).withAttachmentsFrom(tree))
          case _ => None
      case _ => None

    /** The parent `parent` without its constructor arguments. */
    private def parentType(parent: Tree): Tree = parent match
      case Apply(fn, _) => parentType(fn)
      case Annotated(arg, _) => parentType(arg)
      case Select(New(tpt), nme.CONSTRUCTOR) => tpt
      case _ => parent

    /** Is `parent` the parent `AnyRef`, which declares none of the members that the
     *  body of a given instance defines?
     */
    private def isAnyRefParent(parent: Tree): Boolean = parentType(parent) match
      case Ident(name) => name == tpnme.AnyRef || name == tpnme.Object
      case Select(_, name) => name == tpnme.AnyRef || name == tpnme.Object
      case _ => false

    /** Can `parent` be instantiated with `new`? An infix type such as `Int is Ord`
     *  cannot: it stands for a refinement, which is a legal parent of a given instance
     *  but not of an anonymous class.
     */
    private def isClassParent(parent: Tree): Boolean = parentType(parent) match
      case _: Ident | _: Select | _: AppliedTypeTree => true
      case _ => false

    /** Is `tree` a pair `a -> b`? */
    private def isPair(tree: Tree)(using Context): Boolean = tree match
      case InfixOp(_, op, _) => op.name == nme.PUREARROW
      case _ => false

    /** Is `tree` an ascription `e: T` of an expression other than a placeholder? */
    private def isAscribedCall(tree: Tree)(using Context): Boolean = tree match
      case Typed(e, _) => !isSpread(tree) && !e.isInstanceOf[Ident]
      case _ => false

    /** Is `tree` a match `e match { cases }` with a selector, where `e` is not followed by a dot? */
    private def isInfixMatch(tree: Tree)(using Context): Boolean = tree match
      case tree: Match => !tree.selector.isEmpty && !tree.isInline && !isPostfixMatch(tree)
      case _ => false

    /** The lambda `(x1, ..., xn) => body'`, where `body'` is `body` with references to the
     *  placeholder parameters `params` replaced by references to fresh names `xi`
     */
    private def withNamedParams(params: List[ValDef], body: Tree)(using Context): Function =
      val used = collection.mutable.Set[Name]()
      val collectNames = new UntypedTreeTraverser:
        def traverse(tree: Tree)(using Context): Unit =
          tree match
            case Ident(name) => used += name.toTermName
            case tree: MemberDef => used += tree.name.toTermName
            case _ =>
          traverseChildren(tree)
      collectNames.traverse(body)
      val fresh = Iterator.from(0).map(i => termName(if i == 0 then "x" else s"x$i")).filterNot(used.contains)
      val renaming = params.map(_.name -> fresh.next()).toMap
      val rename = new UntypedTreeMap:
        override def transform(tree: Tree)(using Context): Tree = tree match
          case Ident(name: TermName) if renaming.contains(name) => cpy.Ident(tree)(renaming(name))
          case _ => super.transform(tree)
      Function(params.map(p => cpy.ValDef(p)(name = renaming(p.name))), rename.transform(body))

    /** Is `tree` a match `e.match { cases }`, where the selector is followed by a dot? */
    private def isPostfixMatch(tree: Match)(using Context): Boolean =
      !tree.selector.isEmpty && tree.selector.span.exists && tree.span.exists
      && tree.selector.span.end <= tree.span.point // not so for sub-cases
      && tree.source.textContent.substring(tree.selector.span.end, tree.span.point).nn.trim == "."

  /** Should `tree` be printed in Magic syntax? */
  def isMagic(tree: Trees.Tree[?])(using Context): Boolean =
    !tree.hasType && tree.source.ext.isMagic

  /** The maximal length of a line, not counting indentation */
  private val MaxLineWidth = 100

  /** Keywords that are represented as operator names in trees */
  private val keywordOps = Set("and", "or", "not", "in", "is")

  // Magic precedences of operands translated from Scala, where higher binds tighter.
  // Infix operators other than the ones below have precedences between 1 and 10.
  private val LowestPrec = -10 // lambdas, conditionals, assignments, ...
  private val OrPrec = -4
  private val AndPrec = -3
  private val NotPrec = -2
  private val ComparisonPrec = -1
  private val PrefixPrec = 11
  private val SimplePrec = 12

  private val keywordNames: Set[String] =
    Tokens.alphaKeywords.toList.map(Tokens.tokenString(_).nn).toSet

  private val symbolicKeywordNames: Set[String] =
    Tokens.symbolicKeywords.toList.map(Tokens.tokenString(_).nn).toSet

end MagicPrinter
