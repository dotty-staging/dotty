# package dotty.tools
# package dotc
# package printing
from .core import *
from .Contexts import *
from .Flags import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .Constants import *
from .NameKinds import WildcardParamName
from .Comments import Comment
from .ast import Trees, untpd
from .untpd import *
from .Texts import *
from .util import Chars
from .config import Feature
from .magic import Tokens
from .Trees import Backquoted
from .Doc import NoEnd

class MagicPrinter(scalaPrinter: RefinedPrinter, fromScala: Boolean = False, sourceComments: List[Comment] = Nil, extensions: MagicPrinter.Extensions = MagicPrinter.Extensions.unknown)(using Context) extends MagicPrinterComments(sourceComments):
    """ A printer for untyped trees that come from Magic (`.mc`) sources. Trees are
        printed in Magic syntax, in a form that parses back to the same trees.

        Since newlines and indentation are significant in Magic, the printer lays out
        lines itself instead of relying on the line breaking of `Text`. A tree is first
        converted to a `Doc`, which describes lines with indentation levels, and then
        to a `Vertical` text whose elements are single lines.

        If `fromScala` is set, the trees come from a Scala source and are translated
        to Magic syntax. Scala trees that differ from the corresponding Magic trees,
        such as `PrefixOp(!, t)` or `Typed(t, Ident(_*))`, are printed as their Magic
        equivalents, here `not t` and `*t`. Parentheses are added where Magic's
        operator precedences differ from Scala's. Constructs without a Magic
        equivalent are printed in Scala syntax, enclosed in `{{<` and `>}}`.

        `sourceComments` are the comments of the source of the printed trees. They are
        printed with the statements and case clauses they precede or follow, and inline
        next to the trees inside statements, see `MagicPrinterComments`. Doc comments
        that are attached to definitions are printed as docstrings instead.
    """
    from .MagicPrinter import *

    private var inPattern := False
    """ Are we printing a pattern?"""

    private var inDefPattern := False
    """ Are we printing the pattern of a `val` or `var` definition? Unlike other
        patterns, it may not use `_` as a wildcard type, only `?`.
    """

    private var inType := False
    """ Are we printing a type?"""

    private var inBlock := False
    """ Are we printing the statements of a block, as opposed to those of a template
        or a package? In a block, a simple `val x = e` is printed as `x = e`.
    """

    private var keepVals := False
    """ Are `val`s printed with their keyword even in blocks? This is the case for
        blocks inside a line, where `x = e` would be read as a named argument.
    """

    private var inLocalScope := False
    """ Are we inside a block or the body of an anonymous class, possibly in a class
        nested in it? Classes and members defined there are local, so they cannot be
        extended or overridden in other compilation units.
    """

    private var inExtensibleClass := False
    """ Are we printing the constructor or the body of a Scala class or trait that other
        compilation units can extend? Its overridable members are printed as `open`.
    """

    private def inStats[T](block: Boolean, local: Boolean = False)(op: => T): T =
        saved = inBlock
        savedLocal = inLocalScope
        inBlock := block
        if block or local: inLocalScope := True
        try: op
        finally:
            inBlock := saved
            inLocalScope := savedLocal

    private def inExtensible[T](extensible: Boolean)(op: => T): T =
        saved = inExtensibleClass
        inExtensibleClass := extensible
        try: op
        finally: inExtensibleClass := saved

    private var enclosingClass: Option[TypeName] := `None`
    """ The name of the innermost enclosing class or object, or `None` inside an
        anonymous class or outside of classes.
    """

    private var enclosingClasses: List[TypeName] := Nil
    """ The names of all enclosing classes and objects, innermost first"""

    private def inClass[T](owner: MemberDef | Null)(op: => T): T =
        saved = enclosingClass
        savedAll = enclosingClasses
        enclosingClass := if owner == None: `None` else: Some(owner.name.toTypeName)
        if owner != None: enclosingClasses := owner.name.toTypeName :: enclosingClasses
        try: op
        finally:
            enclosingClass := saved
            enclosingClasses := savedAll

    private var selfAlias: Option[TermName] := `None`
    """ The Scala self alias `x` of the innermost enclosing class, if it has one.
        In a type, `x` is printed as `self`, since `x.type` is the same as `this.type`
        there, and the private value `x` that defines the alias in Magic must not
        appear in the signatures of public members. This does not apply in
        refinements, where `self` would refer to the refinement.
    """

    private var breaksAllowed := True
    """ Can lines be broken to keep them short? This is the case in tail positions
        of statements, where nothing follows on the same line.
    """

    private def noBreaks[T](op: => T): T =
        saved = breaksAllowed
        breaksAllowed := False
        try: op
        finally: breaksAllowed := saved

    private def withBreaks[T](op: => T): T =
        saved = breaksAllowed
        breaksAllowed := True
        try: op
        finally: breaksAllowed := saved

    private def inMode[T](pattern: Boolean, tpe: Boolean)(op: => T): T =
        savedPattern = inPattern
        savedType = inType
        inPattern := pattern
        inType := tpe
        try: op
        finally:
            inPattern := savedPattern
            inType := savedType

    private var logicalOpScopes: List[(Name, util.Spans.Span)] := Nil
    """ The scopes in the printed Scala tree that define an operator `&&` or `||`
        themselves, as pairs of operator name and scope span. Within such a scope
        the operator is not translated to `and` or `or`, since this would bypass
        a definition such as `extension (s: String) def &&(t: String)`.
    """

    open def toText(tree: Tree): Text =
        if fromScala:
            def scopes(stats: List[Tree], span: util.Spans.Span): List[(Name, util.Spans.Span)] =
                stats.flatMap:
                    case (stat: DefDef) if stat.name == nme.ZAND or stat.name == nme.ZOR: (stat.name, span) :: Nil
                    case ExtMethods(_, methods): scopes(methods, span)
                    case _: Nil

            collect =
                UntypedDeepFolder[List[(Name, util.Spans.Span)]]: (acc, t) =>
                    match t:
                    case (t: Block): scopes(t.stats, t.span) ++ acc
                    case (t: Template): scopes(t.body, t.span) ++ acc
                    case (t: PackageDef): scopes(t.stats, t.span) ++ acc
                    case _: acc

            logicalOpScopes := collect(Nil, tree)
        tree1 = if fromScala: ScalaNormalizer.transform(tree) else: tree
        initComments(tree1)

        doc =
            match tree1:
            case (tree: PackageDef): topLevel(tree)
            case _: stat(tree)

        lines = assignComments(tree1, doc).render
        if lines.length == 1: Str(lines.head) else: Text.lines(lines.map(Str(_)))

    # ------------- Comments ---------------------------------------------------

    private def endOf(tree: Tree): Int = if tree.span.exists: tree.span.end else: NoEnd
    """ The end of `tree` in the source, or `NoEnd` if it has no span"""

    private def casesDoc(cases: List[CaseDef], end: Int): Doc =
        """ Case clauses on separate lines. `end` is the end of the enclosing tree, see `commentedAll`."""
        Doc.lines(commentedAll(cases, end)(caseDef))

    # ------------- Names, literals, modifiers ---------------------------------

    private def nameStr(tree: NameTree): String =
        if tree.hasAttachment(Trees.Backquoted): s"`{tree.name}`"
        else if fromScala and tree.name.isEmpty: anonymousGivenName(tree)
        else: nameStr(tree.name)

    private def anonymousGivenName(tree: NameTree): String =
        """ The name of an anonymous given `tree`, invented as in Scala (see `desugar.normalizeName`).
            Magic has no anonymous givens.
        """
        impl =
            match tree:
            case ModuleDef(_, impl): impl
            case TypeDef(_, impl: Template): impl
            case (tree: ValOrDefDef): tree.tpt
            case _: EmptyTree

        if impl.isEmpty: nameStr(tree.name) else: nameStr(ast.Desugar.desugar.inventGivenName(impl))

    private def nameStr(tree: NamedArg): String =
        if tree.hasAttachment(Trees.Backquoted): s"`{tree.name}`" else: nameStr(tree.name)

    private def nameStr(name: Name): String =
        if isWildcard(name): "_"
        else if fromScala and name.isEmpty: "_anonymous_"
        else if isScalaSelf(name): "_self_"
        else if fromScala and needsBackquotes(name): s"`{name}`"
        else: name.toString

    private def needsBackquotes(name: Name): Boolean =
        """ Does Scala name `name` need backquotes in Magic? This is the case for keywords
            and for names that do not scan as a single identifier. Since `#` starts a comment
            in Magic, it is not an operator character. For Scala trees, the `Backquoted`
            attachment is not enough, since the Scala parser does not set it for all names
            written with backquotes, e.g. not for the names of selections, and since names
            that are not keywords in Scala can be keywords in Magic. For Magic trees, the
            attachment is set for all backquoted identifiers and selections.
        """
        str = name.toString
        def isOp(ch: Char) = Chars.isOperatorPart(ch) and ch != c'#'

        def isPlainId =
            val (word, ops) = str.span(Chars.isIdentifierPart)
            Chars.isIdentifierStart(str.head) and (ops.isEmpty or word.endsWith("_") and ops.forall(isOp))
            or str.forall(isOp)

        str.nonEmpty and (keywordNames.contains(str) or symbolicKeywordNames.contains(str) or not isPlainId)

    private def isScalaSelf(name: Name): Boolean =
        """ Is `name` the Scala identifier `self`? It is printed as `_self_`, since `self`
            is a keyword in Magic.
        """
        fromScala and name.toTermName == nme._self_

    private def isWildcard(name: Name) =
        name.`is`(WildcardParamName) or name == nme.WILDCARD or name == tpnme.WILDCARD

    private def opStr(op: Ident): String =
        match op.name:
        case nme.not_in: "not in"
        case nme.is_not: "is not"
        case name if fromScala: scalaOpStr(op)
        case name if keywordOps.contains(name.toString) and not op.hasAttachment(Trees.Backquoted):
            name.toString
        case name: nameStr(op)

    private def quoted(str: String): String =
        sb = StringBuilder("\"")
        for ch in str: sb.append(escaped(ch))
        sb.append(c'"').toString

    private def escaped(ch: Char): String =
        match ch:
        case c'"': "\\\""
        case c'\\': "\\\\"
        case c'\n': "\\n"
        case c'\t': "\\t"
        case c'\r': "\\r"
        case c'\b': "\\b"
        case c'\f': "\\f"
        case _ if ch < c' ' or Character.isISOControl(ch): f"\\u{ch.toInt}%04x"
        case _: ch.toString

    private def charLiteral(ch: Char): String =
        """ A character literal `c'x'`, or `c"'"` for a single quote. Braces are doubled
            since `c` is an interpolator.
        """
        match ch:
        case c"'": "c\"'\""
        case c'"': "c'\"'"
        case c'{{': "c'{{'"
        case c'}}': "c'}}'"
        case _: s"c'{escaped(ch)}'"

    private def literalStr(const: Constant): String =
        match const.tag:
        case StringTag: quoted(const.stringValue)
        case BooleanTag: if const.booleanValue: "True" else: "False"
        case NullTag: "None"
        case UnitTag: "()"
        case FloatTag if fromScala: s"({const.floatValue}: Float)"  # no literal suffixes in Magic
        case LongTag if fromScala and not inPattern and const.longValue.isValidInt:
            s"({const.longValue}: Long)"
        # only variables are typed in patterns
        case CharTag: charLiteral(const.charValue)
        case _: const.value.toString  # a Scala `123L` pattern becomes `123`, as does `4294967296L`

    private def numberStr(digits: String, kind: NumberKind): String =
        match kind:
        case NumberKind.Whole(16): insertPrefix(digits, "0x")
        case NumberKind.Whole(2): insertPrefix(digits, "0b")
        case _: digits

    private def insertPrefix(digits: String, prefix: String) =
        if digits.startsWith("-"): "-" + prefix + digits.drop(1) else: prefix + digits

    private def docstring(str: String): Doc =
        " A docstring, as a triple-quoted string if that reproduces the string exactly,\n otherwise as a regular string literal. The lines after the first one are\n indented to the width of the leading `\"\"\"`, plus their own indentation in `str`,\n which is relative to the start of the first line. The closing `\"\"\"` of a\n docstring that spans several lines goes on its own line, aligned with the\n opening `\"\"\"`."
        val first :: rest0 = (str.split("\n", -1).toList: @unchecked)
        rest = rest0.reverse.dropWhile(_.isBlank).reverse  # drop the line of a closing `"""`
        text = (first :: rest).mkString("\n")
        trimmable = first.isBlank and rest.nonEmpty
        if text.contains("\"\"\"") or text.contains(c'\\') or trimmable or rest.isEmpty and text.endsWith("\""):
            Doc(quoted(text))
        else if rest.isEmpty: Doc("\"\"\"" + first + "\"\"\"")
        else:
            restDocs = rest.map(line => if line.isBlank: Doc("") else: Doc("   " + line))
            restDocs.foldLeft(Doc("\"\"\"" + first))(_.over(_)).over(Doc("\"\"\""))

    # The modifiers `mods`. Scala modifiers that Magic lacks are kept in comments if
    #  `inComments` is true. It is false if the caller puts all modifiers in a comment.

    private def modsStr(mods: Modifiers, isUsingParam: Boolean = False, inComments: Boolean = True, isWitness: Boolean = False, addOpen: Boolean = False): String =
        """ The modifiers `mods`, followed by a space if there are any. A Scala `implicit`
            modifier is dropped from a parameter whose clause is printed as `(using ...)`, and
            becomes `witness` if `isWitness`. Otherwise it goes into a comment.
        """
        def commented(str: String) = if inComments: inComment(str) else: str
        annots = mods.annotations.map(annotStr)

        keywords =
            mods.mods.flatMap:
                case (_: Mod.Private):
                    if mods.privateWithin.isEmpty: Some("private") else: Some(s"private[{nameStr(mods.privateWithin)}]")
                case (_: Mod.Protected):
                    if mods.privateWithin.isEmpty: Some("protected")
                    else: Some(s"protected[{nameStr(mods.privateWithin)}]")
                case (_: Mod.Lazy): Some("lazy")
                case (_: Mod.Opaque): Some("opaque")
                case (_: Mod.Override): Some("override")
                case (_: Mod.Sealed): Some("sealed")
                case (_: Mod.Open): Some("open")
                case (_: Mod.Given): if isUsingParam: `None` else: Some("witness")
                case (_: Mod.Inline): Some("inline")
                case (_: Mod.Transparent): Some("transparent")
                case (_: Mod.Into): Some("into")
                case (_: Mod.Erased): Some("erased")
                case (_: Mod.Update): Some("update")
                case (_: Mod.MagicConsume): Some("consume")
                case (_: Mod.Implicit):  # the parameter clause is printed as `(using ...)`
                    if isUsingParam and fromScala: `None`
                    else if isWitness and fromScala: Some("witness")
                    else: Some(commented("implicit"))
                case (_: Mod.Abstract): Some(if mods.`is`(AbsOverride): commented("abstract") else: "abstract")
                case (_: Mod.Infix): Some(commented("infix"))
                case (_: Mod.Tracked): Some(commented("tracked"))
                case _: `None`  # `var` and `case` are printed with the definition keyword

        keywords1 =
            if not addOpen: keywords
            else:
                # `open` follows access modifiers, commented modifiers and `override`, and precedes `lazy` and the like
                val (before, after) =
                    keywords.span: kw =>
                        kw.startsWith("private") or kw.startsWith("protected") or kw.startsWith("#[") or kw == "override"
                before ++ ("open" :: after)

        (annots ++ keywords1).map(_ + " ").mkString

    private def annotStr(annot: Tree): String =
        def recur(t: Tree): String =
            match t:
            case Apply(fn, Nil) if isNewSelect(fn): recur(fn)
            case Apply(fn, args): recur(fn) + argsStr(args, isUsing(t))
            case Select(New(tpt), nme.CONSTRUCTOR): typ(tpt).text
            case _: expr(t).text

        "@" + recur(annot)

    private def isNewSelect(t: Tree) =
        match t:
        case Select(New(_), nme.CONSTRUCTOR): True
        case _: False

    private def isUsing(t: Tree) =
        match t:
        case (t: Apply): t.applyKind == Trees.ApplyKind.Using
        case _: False

    private def argsStr(args: List[Tree], `using`: Boolean): String =
        match commaSep(args.map(elemExpr)).text:
        case str: (if `using`: "(using " else: "(") + str + ")"

    # ------------- Statements and definitions --------------------------------

    private def topLevel(tree: PackageDef): Doc =
        if fromScala: packageDoc(tree)
        else:
            # The package is implied by the location of the source file, so it can only
            # be shown as a comment.
            stats =
                match tree.stats:
                case (ModuleDef(_, impl) as mdef) :: Nil if mdef.hasAttachment(TopLevelWrapper): impl.body
                case stats: stats

            body = statsDoc(stats)
            if tree.pid.name == nme.EMPTY_PACKAGE: body else: Doc(s"# package {qualStr(tree.pid)}").over(body)

    private def packageDoc(tree: PackageDef): Doc =
        """ A Scala package clause and its statements. Packages are implied by the
            location of Magic source files, so package clauses are commented out.
        """
        body = statsDoc(tree.stats, endOf(tree))
        if tree.pid.name == nme.EMPTY_PACKAGE: body else: Doc(s"# package {qualStr(tree.pid)}").over(body)

    # Statements on separate lines. Multi-line definitions are separated by blank lines.
    #  `end` is the end of the enclosing tree, see `commentedAll`.
    # The statements `stats` on separate lines. Statements that are on the same
    #  line in the source are printed on the same line, separated by `;`, if possible.
    #  Consecutive imports or exports are always on separate lines. Several statements are never printed on a single line, since a sequence of
    #  statements in an expression must be laid out like a block. Each reference of a
    #  `uses` clause is a statement of its own. Consecutive references are printed as
    #  one `uses` clause if they fit on a line.

    private def isCaptureCheckingSelector(imp: Import, sel: ImportSelector): Boolean =
        """ Is `sel` the selector `captureChecking` or `separationChecking` of a Scala import
            from `language.experimental`? Such selectors are dropped, since capture checking
            and separation checking are always on in Magic.
        """
        fromScala and (sel.imported.name == nme.captureChecking or sel.imported.name == nme.separationChecking)
        and languageImport(imp.expr).contains(nme.experimental)

    private def isCaptureCheckingImport(tree: Tree): Boolean =
        """ Is `tree` a Scala import of only `captureChecking` and `separationChecking`
            from `language.experimental`?
        """
        match tree:
        case (imp: Import): imp.selectors.forall(isCaptureCheckingSelector(imp, _))
        case _: False

    private def statsDoc(stats: List[Tree], end: Int = NoEnd): Doc =
        stats1 = stats.filterNot(stat => stat.isEmpty or isCaptureCheckingImport(stat))
        docs = commentedAll(stats1, end)(stat)

        def layout(joinLines: Boolean): Doc =
            var result: Doc | Null := None
            var prevIsMultiLineDef := False
            var prev: Tree := EmptyTree
            var prevDoc := Doc("")
            for (t, stDoc) in stats1.zip(docs):
                isUse = t.isInstanceOf[UseRef]
                doc = if isUse: Doc("uses ") ~ stDoc else: stDoc
                isMultiLineDef = isDefinition(t) and not doc.isSingleLine
                result :=
                    if result == None: doc
                    else if isUse and prev.isInstanceOf[UseRef] and not hasOwnLineCommentBefore(t) and fits(result.nn ~ ", " ~ stDoc):
                        result.nn ~ ", " ~ stDoc
                    else if isMultiLineDef or prevIsMultiLineDef: result.nn.over(Doc.blank).over(doc)
                    else if joinLines and prevDoc.isSingleLine and doc.isSingleLine and not endsInInlineSuite(prev) and not (isImport(prev) and isImport(t)) and isOnSameLine(prev, t) and fits(result.nn ~ "; " ~ doc):
                        result.nn ~ "; " ~ doc
                    else: result.nn.over(doc)
                prevIsMultiLineDef := isMultiLineDef
                prev := t
                prevDoc := doc
            if result == None: Doc("") else: result.nn

        joined = layout(joinLines = True)
        if joined.isSingleLine and stats1.length > 1: layout(joinLines = False) else: joined

    private def isImport(t: Tree) = t.isInstanceOf[ImportOrExport]

    private def isOnSameLine(prev: Tree, t: Tree): Boolean =
        """ Does the source have statement `t` on the line where the statement `prev` before it ends?"""
        prev.span.exists and not prev.span.isSynthetic and t.span.exists and not t.span.isSynthetic
        and continuesLine(t.span.start, t.span.end)

    private def endsInInlineSuite(tree: Tree): Boolean =
        """ Does `tree`, printed on a single line, end in a suite after `:`? A suite on a
            line extends over the following statements separated by `;`.
        """
        match tree:
        case (_: If) | (_: Match) | (_: CaseDef) | (_: WhileDo) | (_: ForDo) | (_: ForYield) | (_: Try) | (_: ParsedTry) | (_: TryExcept) | (_: With) | (_: Block):
            True
        case PostfixIf(_, _, elsep): endsInInlineSuite(elsep)
        case (tree: ValOrDefDef): endsInInlineSuite(tree.rhs)
        case (tree: PatDef): endsInInlineSuite(tree.rhs)
        case (tree: TypeDef): endsInInlineSuite(tree.rhs)
        case Assign(_, rhs): endsInInlineSuite(rhs)
        case Function(_, body): endsInInlineSuite(body)
        case Return(expr, _): endsInInlineSuite(expr)
        case Throw(expr): endsInInlineSuite(expr)
        case InfixOp(_, _, right): endsInInlineSuite(right)
        case PrefixOp(_, od): endsInInlineSuite(od)
        case (_: MatchTypeTree) | (_: TypeBoundsTree): True
        case _: False

    private def isDefinition(t: Tree) =
        match t:
        case (_: MemberDef) | (_: ExtMethods): True
        case _: False

    private def stat(tree: Tree): Doc =
        inMode(pattern = False, tpe = False):
            savedBreaks = breaksAllowed
            breaksAllowed := True

            doc =
                try: statCore(tree)
                finally: breaksAllowed := savedBreaks

            match tree:
            case (tree: MemberDef):
                # A trailing docstring is not indented, since at the indentation of a
                # multi-line body it would be parsed as the result of the body.
                withDoc =
                    match tree.rawComment:
                    case Some(comment) if not hasLeadingDoc(tree): doc.over(docstring(commentStr(comment)))
                    case _: doc

                if tree.hasEndMarker: withDoc.over(Doc(s"end {nameStr(tree)}")) else: withDoc
            case _: doc
    end stat

    private def statCore(tree: Tree): Doc =
        match tree:
        case (tree: MemberDef) if fromScala and not isTranslatableDef(tree): untranslatable(tree)
        case (tree: PackageDef) if fromScala: packageDoc(tree)
        case (tree: ValDef): valDef(tree)
        case (tree: DefDef): defDef(tree)
        case (tree: TypeDef): typeDef(tree)
        case (tree: ModuleDef): moduleDef(tree)
        case (tree: PatDef): patDef(tree)
        case (tree: ExtMethods): extMethods(tree)
        case (tree: Import):
            importDoc("import", tree.expr, magicSelectors(tree).filterNot(isCaptureCheckingSelector(tree, _)))
        case (tree: Export):
            # Magic exports always have the form `from p export ...`, so there is
            # no translation for Scala's `export a as b`, where `a` is an identifier.
            if tree.expr.isEmpty: untranslatable(tree)
            else: importDoc("export", tree.expr, magicSelectors(tree))
        case Derive(qualids): Doc("derive ") ~ commaSep(qualids.map(typ))
        case Parens(t) if fromScala and not isAscription(t):
            # Parentheses are not needed around a statement, and in Magic, an
            # expression that spans several lines cannot be in parentheses
            doc = expr(t)
            if doc.isSingleLine: anchored(tree, Doc("(") ~ doc ~ ")") else: doc
        case _: expr(tree)

    private def isMultiLineBody(rhs: Tree): Boolean =
        """ Does the right-hand side `rhs` of a definition span several lines? In Scala,
            this means that `rhs` is not on the line of the definition in the source. In
            Magic, a block is taken to do so, since it keeps a leading docstring of the source.
        """
        isMultiLineInSource(rhs :: Nil).getOrElse:
            not fromScala and rhs.isInstanceOf[Block] or not blockDoc(rhs).isSingleLine

    private def isMultiLineInSource(trees: List[Tree]): Option[Boolean] =
        """ In a translation from Scala, are the `trees` not on the line where the code
            before them ends? None if this is not known.
        """
        spanned = trees.filter(t => t.span.exists and not t.span.isSynthetic)
        if fromScala and spanned.nonEmpty:
            Some(not continuesLine(spanned.map(_.span.start).min, spanned.map(_.span.end).max))
        else: `None`

    private def hasLeadingDoc(tree: MemberDef): Boolean = tree.hasAttachment(LeadingDocKey)
    """ Is the docstring of `tree` printed as the first statement of its body?"""

    private def leadingDoc(tree: MemberDef, multiLineBody: => Boolean): List[Doc] =
        """ The docstring of `tree` as the first statement of its body, if the body spans
            several lines. Otherwise, the docstring follows the definition, see `stat`.
        """
        match tree.rawComment:
        case Some(comment) if not tree.mods.isAllOf(EnumCase) and multiLineBody:
            tree.putAttachment(LeadingDocKey, ())
            docstring(commentStr(comment)) :: Nil
        case _:
            tree.removeAttachment(LeadingDocKey)
            Nil

    private def commentStr(comment: Comments.Comment): String =
        " The text of a docstring, where the lines after the first one are indented\n relative to the start of the first line. Scaladoc comments are stripped of\n their delimiters and leading asterisks, so that the text keeps its columns when\n the opening delimiter becomes `\"\"\"` and the ` * ` at the start of a line becomes\n three spaces. A triple-quoted Magic docstring is stripped of its indentation\n in the source."
        if fromScala and comment.raw.startsWith("/**"):
            val first :: rest =
                (comment.raw.stripPrefix("/**").stripSuffix("*/").split("\n").toList.map(_.stripTrailing.nn): @unchecked)

            rest1 =
                rest.map: line =>
                    text = line.dropWhile(Chars.isWhitespace)
                    if text.startsWith("* "): text.drop(2)
                    else if text.startsWith("*"): text.drop(1)
                    else: text

            lines = (if first.isBlank: "" else: first) :: rest1
            lines.dropWhile(_.isEmpty).reverse.dropWhile(_.isEmpty).reverse.mkString("\n")
        else if not fromScala and isTripleQuoted(comment):
            margin = sourceColumn(comment.span.start) + 3
            val first :: rest = (comment.raw.split("\n", -1).toList: @unchecked)
            (first :: rest.map(line => line.drop(line.takeWhile(_ == c' ').length `min` margin))).mkString("\n")
        else: comment.raw

    private def valDef(tree: ValDef): Doc =
        val ValDef(name, tpt, _) = tree
        mods = tree.mods
        if name == nme._self_ and mods.flags.isEmpty and tree.rhs.isEmpty and not isInferred(tpt) and not tree.hasAttachment(Backquoted) and (not fromScala or tree.hasAttachment(SelfDefKey)):
            Doc("val self: ") ~ typ(tpt)
        else:
            isSimple =
                mods.isAllOf(PrivateLocal) and not mods.`is`(Mutable)
                and not mods.mods.exists(_.isInstanceOf[Mod.Private])

            keyword =
                if mods.`is`(Mutable): "var "
                else if isSimple or isSimpleLocal(tree): ""
                else if isConstantFinalVal(tree): "inline val "
                else: "val "

            # `final val x = 1L` becomes `inline val x: Long = 1`, since Magic has no literal suffixes
            val (tpt1, rhs1) =
                match tree.rhs:
                case Literal(const) as rhs if keyword == "inline val " and isLongOrFloatLiteral(rhs):
                    witness val given_SourceFile: util.SourceFile = tree.source
                    if const.tag == LongTag: (Ident(tpnme.Long), Number(const.longValue.toString, NumberKind.Whole(10)))
                    else: (Ident(tpnme.Float), Number(const.floatValue.toString, NumberKind.Decimal))
                case rhs: (tpt, rhs)
            addOpen = keyword == "val " and needsOpenMember(tree.name, mods, hasRhs = not tree.rhs.isEmpty)

            head =
                typedOpt(Doc(modsStr(mods, isWitness = True, addOpen = addOpen) + keyword + nameStr(tree)), tpt1)

            if rhs1.isEmpty: head
            else:
                match rhs1:
                case Ident(nme.WILDCARD) if fromScala and mods.`is`(Mutable): head ~ s" := {inBraces("_")}"  # default initialization
                case rhs:
                    rhsDoc(head, if mods.`is`(Mutable): ":=" else: "=", rhs, leadingDoc(tree, isMultiLineBody(rhs)))

    private def isConstantFinalVal(tree: ValDef): Boolean =
        """ Is `tree` a Scala `final val` that likely has a constant type? Magic has no
            `final`; it is printed as an `inline val`, which also has a constant type.
            A `final val` qualifies if it is not a parameter or an override, has an inferred
            or literal type, and its right-hand side looks like a constant expression, or
            if it has an inferred type and its right-hand side is a Long or Float literal.
            In Magic, `inline val x: Long = 1` narrows the type of `x` to the constant type.
        """
        fromScala and tree.mods.`is`(Final) and not tree.mods.isOneOf(Param | ParamAccessor | Override)
        and (isInferred(tree.tpt) and isLongOrFloatLiteral(tree.rhs) or (isInferred(tree.tpt) or tree.tpt.isInstanceOf[SingletonTypeTree] or tree.tpt.isInstanceOf[Literal]) and isConstantLike(tree.rhs))

    private def isLongOrFloatLiteral(tree: Tree): Boolean =
        match tree:
        case Literal(const): const.tag == LongTag or const.tag == FloatTag
        case _: False

    private def isConstantLike(tree: Tree): Boolean =
        """ Could `tree` be a constant expression? This is the case for literals, references,
            and operations on them, but not for calls, which might have side effects. Float
            literals and Long literals in the Int range are excluded, since they are printed
            as ascriptions such as `(1: Long)`, which are not constant. Larger Long literals
            are printed as plain numbers, which Magic types as Long constants. A selection
            on a literal, such as `"Int".N`, is a call and therefore not constant.
        """
        match tree:
        case Literal(const):
            match const.tag:
            case LongTag: not const.longValue.isValidInt
            case FloatTag: False
            case _: True
        case (_: Number) | (_: Ident): True
        case Select(qual, _): not isLiteral(qual) and isConstantLike(qual)
        case InfixOp(l, _, r): isConstantLike(l) and isConstantLike(r)
        case PrefixOp(_, od): isConstantLike(od)
        case Parens(t): isConstantLike(t)
        case _: False

    private def isLiteral(tree: Tree): Boolean =
        """ Is `tree` a literal, possibly in parentheses?"""
        match tree:
        case (_: Literal) | (_: Number): True
        case Parens(t): isLiteral(t)
        case _: False

    private def isSimpleLocal(tree: ValDef): Boolean =
        """ Is `tree` a `val x = e` in a block that can be written `x = e`? This requires
            a name that is an alphanumeric identifier, no modifiers or annotations, and no type.
        """
        mods = tree.mods
        inBlock and not keepVals and mods.flags.isEmpty and mods.mods.isEmpty and mods.annotations.isEmpty and isInferred(tree.tpt) and not tree.rhs.isEmpty and tree.name != nme.WILDCARD and Chars.isIdentifierStart(tree.name.firstCodePoint.toChar)
        and not nameStr(tree).startsWith("`")

    private def typedOpt(prefix: Doc, tpt: Tree): Doc =
        """ `prefix: tpt`, or just `prefix` if `tpt` is missing"""
        if isInferred(tpt): prefix else: ascribed(prefix) ~ typ(tpt)

    private def isInferred(tpt: Tree) = tpt.isEmpty or tpt.isInstanceOf[TypeTree]
    """ Is `tpt` a missing type?"""

    private def defDef(tree: DefDef): Doc =
        val DefDef(name, paramss, tpt, _) = tree
        if fromScala and tree.mods.`is`(Implicit) and not isWitnessDef(tree):
            if isConversionDef(tree): conversionWitness(tree) else: untranslatable(tree)
        else:
            head =
                typedOpt(
                    Doc(modsStr(tree.mods, isWitness = isWitnessDef(tree), addOpen = name != nme.CONSTRUCTOR and needsOpenMember(name, tree.mods, hasRhs = not tree.rhs.isEmpty)) + "def " + nameStr(tree)) ~ paramssDoc(paramss),
                    tpt
                )

            if tree.rhs.isEmpty: head
            else: rhsDoc(head, "=", tree.rhs, leadingDoc(tree, isMultiLineBody(tree.rhs)))

    private def isWitnessDef(tree: DefDef): Boolean =
        """ Can `tree`, if it is an implicit method, be a `witness def`? This is the case if its
            term parameters are all implicit. Other implicit methods are implicit conversions.
        """
        tree.paramss.forall:
            case (vparam: ValDef) :: _: vparam.mods.isOneOf(GivenOrImplicit)
            case Nil: False
            case _: True  # type parameters

    private def isConversionDef(tree: DefDef): Boolean =
        """ Is `tree`, an implicit method that is not a witness def, an implicit conversion
            that can be a witness object? Its first term parameter clause must have a single
            explicit parameter, and all later term parameter clauses must be implicit.
            It must not override another definition, since an object cannot override a method.
        """
        match tree.paramss.dropWhile(_.headOption.exists(_.isInstanceOf[TypeDef])):
        case ((vparam: ValDef) :: Nil) :: rest:
            not vparam.mods.isOneOf(GivenOrImplicit) and not tree.mods.`is`(Override) and rest.forall:
                case (vparam: ValDef) :: _: vparam.mods.isOneOf(GivenOrImplicit)
                case _: False
        case _: False

    private def conversionWitness(tree: DefDef): Doc =
        """ A Scala implicit conversion

                implicit def c[Ts](x: A)(implicit ...): B = rhs

            becomes a witness object

                witness object c extends ImplicitConversion:
                    def apply[Ts](x: A)(using ...): B = rhs

            The object keeps the access modifiers, annotations and docstring, and the
            `apply` method keeps `inline` and `transparent`.
        """
        def isMethodMod(mod: Mod) = mod.isInstanceOf[Mod.Inline] or mod.isInstanceOf[Mod.Transparent]
        objMods = tree.mods.withMods(tree.mods.mods.filterNot(isMethodMod))

        # `Final`, which is not printed, keeps the method from becoming `open` in an open class
        applyMods =
            Modifiers(
                tree.mods.flags & (Inline | Transparent) | Final,
                mods = tree.mods.mods.filter(isMethodMod)
            )

        applyDef = cpy.DefDef(tree)(name = nme.apply).withMods(applyMods)
        applyDef.removeAttachment(Trees.DocComment)

        head =
            Doc(modsStr(objMods, isWitness = True) + "object " + nameStr(tree) + " extends ImplicitConversion")

        colon(head).block(Doc.lines(leadingDoc(tree, multiLineBody = True) :+ defDef(applyDef)))

    private def paramssDoc(paramss: List[ParamClause], isClass: Boolean = False, isCaseClass: Boolean = False): Doc =
        var firstTermClause := True
        commaSep(local:
            paramss.map: clause =>
                match clause:
                case (_: TypeDef) :: _:
                    Doc("[") ~ commaSep(clause.map(tp => typeParam(tp.asInstanceOf[TypeDef]))) ~ "]"
                case _:
                    vparams = clause.asInstanceOf[List[ValDef]]
                    isFirst = firstTermClause
                    firstTermClause := False
                    doc = termParamsDoc(vparams, isClass, isCaseClass and isFirst)

                    # Scala adds an empty parameter list before a leading `implicit` clause of a
                    # class, but not before a `using` clause, which the `implicit` clause becomes
                    addEmpty =
                        fromScala and isClass and isFirst and vparams.nonEmpty and vparams.head.mods.`is`(Implicit)

                    if addEmpty: Doc("()") ~ doc else: doc
        , sep = "")

    private def termParamsDoc(vparams: List[ValDef], isClass: Boolean, isFirstCaseClause: Boolean): Doc =
        # A Scala `(implicit ...)` clause is translated to a `(using ...)` clause
        isUsing = vparams.nonEmpty and vparams.head.mods.isOneOf(if fromScala: GivenOrImplicit else: Given)
        isContextTypes = isUsing and vparams.forall(_.mods.`is`(Synthetic))

        params =
            if isContextTypes: vparams.map(p => typ(p.tpt))
            else: vparams.map(termParam(_, isClass, isFirstCaseClause))

        Doc(if isUsing: "(using " else: "(") ~ commaSep(params) ~ ")"

    private def termParam(param: ValDef, isClass: Boolean, isFirstCaseClause: Boolean): Doc =
        mods = param.mods

        keyword =
            if not isClass: ""
            else if mods.`is`(Mutable): "var "
            else if not mods.`is`(Local) and not isFirstCaseClause: "val "
            else: ""

        default = if param.rhs.isEmpty: Doc("") else: Doc(" = ") ~ prefixExpr(param.rhs)
        name = nameStr(param)
        addOpen = keyword == "val " and needsOpenMember(param.name, mods, hasRhs = True)
        anchored(
            param,
            ascribed(Doc(modsStr(mods, isUsingParam = True, addOpen = addOpen) + keyword + name)) ~ typ(param.tpt) ~ default
        )

    private def typeParam(tparam: TypeDef, varianceOK: Boolean = True): Doc =  # F[_] or _
        """ A type parameter. Magic allows variances only for parameters of classes."""
        if fromScala and (tparam.rhs.isInstanceOf[LambdaTypeTree] or isWildcard(tparam.name)):
            untranslatable(tparam)
        else: anchored(tparam, typeParamCore(tparam, varianceOK or not fromScala))

    private def typeParamCore(tparam: TypeDef, varianceOK: Boolean): Doc =
        mods = tparam.mods

        variance =
            if mods.`is`(Covariant): "+"
            else if mods.`is`(Contravariant): "-"
            else: ""

        hat = if tparam.hasAttachment(Trees.CaptureVar): "^" else: ""
        varianceStr = if varianceOK or variance.isEmpty: variance else: inComment(variance)
        Doc(modsStr(mods) + varianceStr + nameStr(tparam) + hat) ~ boundsDoc(tparam.rhs)

    private def boundsDoc(rhs: Tree): Doc =
        match rhs:
        case TypeBoundsTree(lo, hi, alias):
            loDoc = if lo.isEmpty: Doc("") else: Doc(" >: ") ~ typ(lo)
            hiDoc = if hi.isEmpty: Doc("") else: Doc(" <: ") ~ typ(hi)
            loDoc ~ hiDoc ~ (if alias.isEmpty: Doc("") else: Doc(" = ") ~ typ(alias))
        case ContextBounds(bounds, cxBounds):
            cbs =
                cxBounds.map:
                    case ContextBoundTypeTree(tycon, _, ownName) as bounds:
                        asStr =
                            if ownName.isEmpty: ""
                            else if bounds.hasAttachment(Backquoted): s" as `{ownName}`"
                            else: s" as {nameStr(ownName)}"

                        typ(tycon) ~ asStr
                    case cb: typ(cb)

            ascribed(boundsDoc(bounds)) ~ (if cbs.length == 1: cbs.head else: Doc("(") ~ commaSep(cbs) ~ ")")
        case _: Doc("")

    private def isVisibleElsewhere(mods: Modifiers): Boolean =
        """ Is a definition with modifiers `mods` visible in other compilation units? This is
            not the case for private and local definitions, and for definitions that are
            `private[C]` for an enclosing class or object `C`.
        """
        not inLocalScope and not (mods.`is`(Private) and mods.privateWithin.isEmpty)
        and not (not mods.privateWithin.isEmpty and enclosingClasses.contains(mods.privateWithin))

    private def isExtensibleElsewhere(mods: Modifiers): Boolean =
        """ Can the Scala class or trait with modifiers `mods` be extended in other compilation
            units? This is the case if it is visible there and is not final or sealed. Enums
            cannot be extended, and case classes are sealed in Magic unless they are `open`.
        """
        fromScala and not mods.isOneOf(Enum | Final | Sealed) and (not mods.`is`(Case) or mods.`is`(Open))
        and isVisibleElsewhere(mods)

    private def needsOpen(tree: TypeDef): Boolean =
        """ Should the Scala class `tree` be printed as `open`? A Scala class can be extended
            in other compilation units unless it is final or sealed, whereas Magic requires
            such a class to be `open` (see `Namer`). Traits and abstract classes need no `open`,
            and neither do classes that `extensions` tells are not extended elsewhere.
        """
        isExtensibleElsewhere(tree.mods) and not tree.mods.isOneOf(Trait | Open | Abstract)
        and extensions.isExtendedElsewhere(tree.name.toString)

    private def needsOpenMember(name: Name, mods: Modifiers, hasRhs: Boolean): Boolean =
        """ Should the Scala member `name` with modifiers `mods` be printed as `open`? Magic
            requires a concrete val or method to be `open` if it is overridden in another
            compilation unit (see `RefChecks`). This applies to the members of classes and traits
            that other units can extend, unless the member is final, private, inline, mutable,
            or a given or implicit, which are rarely overridden, or `extensions` tells that it
            is not overridden elsewhere.
        """
        inExtensibleClass and not inBlock and hasRhs and not mods.isOneOf(Final | Open | Inline | Given | Implicit | Mutable | Deferred) and isVisibleElsewhere(mods)
        and extensions.isOverriddenElsewhere(name.toString)

    private def typeDef(tree: TypeDef): Doc =
        match tree.rhs:
        case (impl: Template):  # an implicit class
            if tree.mods.isAllOf(EnumCase): enumCase(tree, impl, tree.mods)
            else if fromScala and tree.mods.`is`(Implicit): untranslatable(tree)
            else:
                keyword =
                    if tree.mods.`is`(Trait): "trait "
                    else if tree.mods.`is`(Enum): "enum "
                    else if tree.mods.`is`(Case): "case class "
                    else: "class "

                openStr = if needsOpen(tree): "open " else: ""

                constr =
                    inExtensible(isExtensibleElsewhere(tree.mods))(constrDoc(impl.constr, tree.mods.`is`(Case)))

                templateDoc(
                    Doc(modsStr(tree.mods) + openStr + keyword + nameStr(tree)) ~ constr,
                    impl,
                    tree,
                    endOf(tree)
                )
        case rhs:
            hat = if tree.hasAttachment(Trees.CaptureVar): "^" else: ""
            head = Doc(modsStr(tree.mods) + "type " + nameStr(tree) + hat)
            val (tparams, body) =
                match rhs:
                case LambdaTypeTree(tparams, body): (tparams, body)
                case _: (Nil, rhs)

            headWithParams =
                if tparams.isEmpty: head
                else: head ~ "[" ~ commaSep(tparams.map(typeParam(_, varianceOK = False))) ~ "]"

            # The right-hand side stays on the first line, since a type cannot start
            # on an indented line
            match body:
            case (_: TypeBoundsTree) | (_: ContextBounds): headWithParams ~ boundsDoc(body)
            case MatchTypeTree(bound, _, _) if not bound.isEmpty:
                headWithParams ~ " <: " ~ typ(bound) ~ " = " ~ typ(body)
            case _: headWithParams ~ " = " ~ typ(body)

    private def constrDoc(constr: DefDef, isCaseClass: Boolean): Doc =
        """ The type and value parameters of a class. Magic constructors take no modifiers,
            so the modifiers of a Scala constructor are kept in a comment.
        """
        mods =
            str = modsStr(constr.mods, inComments = False).trim
            if str.isEmpty: str else: inComment(str)

        val (tparams, vparamss) =
            constr.paramss.span:
                case (_: TypeDef) :: _: True
                case _: False
        paramssDoc(tparams) ~ (if mods.isEmpty: "" else: " " + mods.trim + (if vparamss.isEmpty: "" else: " ")) ~ paramssDoc(vparamss, isClass = True, isCaseClass)

    private def templateDoc(head: Doc, impl: Template, owner: MemberDef | Null = None, end: Int = NoEnd): Doc =
        """ The template `impl` of the definition `owner`, which follows `head`, the
            definition up to its parents. The docstring of `owner` is printed at the start
            of the body if the body spans several lines.
        """
        parents =
            if impl.parents.isEmpty: Doc("")
            else: Doc(" extends ") ~ noBreaks(commaSep(impl.parents.map(parentDoc)))

        moduleDoc(head ~ parents, impl, owner, end)

    # `head`, followed by `:` and the module body of `impl` if it is not empty. If
    #  `owner` is given, its docstring is printed at the start of the body if the body
    #  spans several lines. In a translation from Scala, the parts of the template
    #  that are statements in Magic become statements at the start of the body: a
    #  `derives` clause becomes a `derive` statement, a `uses` clause a `uses` statement,
    #  and a self alias `x: T =>` becomes `val self: T` followed by
    #  `private val x: {self} = self`.

    private def moduleDoc(head: Doc, impl: Template, owner: MemberDef | Null, end: Int, isNew: Boolean = False): Doc =
        """ The template `impl` with the given `head`. If `isNew`, it is the template of
            an anonymous class.
        """
        scalaStats =
            if not fromScala: Nil
            else:
                witness val given_SourceFile: util.SourceFile = impl.source
                val (_ as `uses`, derived) = impl.derived.partition(_.isInstanceOf[UseRef])
                val `derive` = if derived.isEmpty: Nil else: Derive(derived) :: Nil
                _self_ = impl._self_

                selfDef =
                    if _self_.isEmpty or isInferred(_self_.tpt): Nil
                    else: ValDef(nme._self_, _self_.tpt, EmptyTree).withAttachment(SelfDefKey, ()) :: Nil

                selfAlias =
                    if _self_.isEmpty or _self_.name == nme.WILDCARD: Nil
                    else:
                        ValDef(_self_.name, SingletonTypeTree(This(EmptyTypeIdent)), This(EmptyTypeIdent)).withMods(Modifiers(Private, mods = Mod.Private() :: Nil)) :: Nil

                `derive` ++ `uses` ++ selfDef ++ selfAlias

        body = scalaStats ++ impl.body.filterNot(_.isEmpty)

        extensible =
            match owner:
            case (owner: TypeDef): isExtensibleElsewhere(owner.mods)
            case _: False  # objects, anonymous classes, and enum cases

        savedAlias = selfAlias
        selfAlias :=
            if not fromScala or impl._self_.isEmpty or impl._self_.name == nme.WILDCARD: `None`
            else: Some(impl._self_.name)

        bodyDoc =
            try:
                inClass(owner)(inExtensible(extensible)(inStats(block = False, local = isNew)(statsDoc(body, end))))
            finally: selfAlias := savedAlias

        leading =
            if owner == None: Nil
            else: leadingDoc(owner, isMultiLineInSource(body).getOrElse(not bodyDoc.isSingleLine))

        if body.isEmpty and leading.isEmpty:
            # Scala's `new C {}` creates an anonymous class, but Magic's `new C` does not.
            # Scala's `new {}` stays `new AnyRef`, which can also be written inside a line.
            if isNew and fromScala and impl.parents.nonEmpty: colon(head).block(Doc("pass")) else: head
        else: colon(head).block(Doc.lines(leading :+ bodyDoc))

    private def parentDoc(parent: Tree): Doc =
        match parent:
        case Apply(fn, args): parentDoc(fn) ~ argsDoc(args, isUsing(parent))
        case Select(New(tpt), nme.CONSTRUCTOR): typ(tpt)
        case Annotated(arg, annot): parentDoc(arg) ~ " " ~ annotStr(annot)
        case (_: InfixOp): Doc("(") ~ typ(parent) ~ ")"  # a parent must be a simple type
        case _: typ(parent)

    private def moduleDef(tree: ModuleDef): Doc =
        if tree.mods.isAllOf(EnumCase): enumCase(tree, tree.impl, tree.mods)
        else:
            keyword = if tree.mods.`is`(Case): "case object " else: "object "
            templateDoc(
                Doc(modsStr(tree.mods, isWitness = True) + keyword + nameStr(tree)),
                tree.impl,
                tree,
                endOf(tree)
            )

    private def enumCase(cas: NameTree, impl: Template, mods: Modifiers): Doc =
        constr =
            if impl.constr.paramss.isEmpty and impl.constr.mods.flags.isEmpty: Doc("")
            else: constrDoc(impl.constr, isCaseClass = True)

        templateDoc(Doc(modsStr(mods) + "case " + nameStr(cas)) ~ constr, impl, end = endOf(cas))

    private def patDef(tree: PatDef): Doc =
        val PatDef(mods, pats, tpt, rhs) = tree
        if mods.isAllOf(EnumCase): Doc(modsStr(mods) + "case ") ~ commaSep(pats.map(expr))
        else:
            keyword = if mods.`is`(Mutable): "var " else: "val "
            if pats.length > 1:
                # Scala's `val x, y: T = e` is `val x: T = e; val y: T = e`
                Doc.lines:
                    pats.map:
                        case (id: Ident): valDef(ValDef(id.name.asTermName, tpt, rhs)(using tree.source).withMods(mods))
                        case p: patDef(PatDef(mods, p :: Nil, tpt, rhs)(using tree.source))
            else:
                head = Doc(modsStr(mods) + keyword) ~ defPat(pats.head)
                rhsDoc(head, if mods.`is`(Mutable): ":=" else: "=", rhs)

    private def extMethods(tree: ExtMethods): Doc =
        head = Doc("extension ") ~ paramssDoc(tree.paramss)
        match tree.methods:
        case meth :: Nil:
            methDoc = stat(meth)
            if methDoc.isSingleLine: head ~ " " ~ methDoc else: colon(head).block(methDoc)
        case meths: colon(head).block(inStats(block = False)(statsDoc(meths, endOf(tree))))

    private def magicSelectors(tree: ImportOrExport): List[ImportSelector] =
        """ The selectors of an import or export. Scala's given selectors `given` and
            `given T` all become a single `witness *` selector, which comes last, after
            a wildcard `*` if there is one. Magic has no typed witness selectors, so
            `given T` imports all witnesses, not just those of type `T`.
        """
        selectors = tree.selectors
        if fromScala and selectors.exists(_.isGiven):
            witness val given_SourceFile: util.SourceFile = tree.source
            val (givens, others) = selectors.partition(_.isGiven)
            val (wildcards, named) = others.partition(_.isWildcard)
            named ++ wildcards :+ ImportSelector(Ident(nme.EMPTY).withSpan(givens.head.imported.span))
        else: selectors

    private def importDoc(keyword: String, expr: Tree, selectors: List[ImportSelector]): Doc =
        def renamingStr(sel: ImportSelector) =
            if sel.renamed.isEmpty: "" else: s" as {expr2str(sel.renamed)}"

        def selectorStr(sel: ImportSelector) =
            if sel.isGiven: "witness *"
            else if sel.imported.name == nme.WILDCARD: "*"
            else: nameStr(sel.imported) + renamingStr(sel)

        isImport = keyword == "import"
        source = if isImport and fromScala: importSourceStr(expr) else: qualStr(expr)
        match selectors:
        case sel :: Nil if isImport and expr.isEmpty: #[ `import a [as b]` ]# Doc(s"{keyword} {selectorStr(sel)}")
        case sel :: Nil if isImport and sel.imported.name != nme.WILDCARD and not sel.renamed.isEmpty and isQualId(expr) and not source.startsWith("."):
            # `import p.x as y`. Without a renaming, `import p.x` is printed as
            # `from p import x`, which means the same in Magic and Python.
            Doc(s"{keyword} {source}.{selectorStr(sel)}")
        case _: Doc(s"from {source} {keyword} {selectors.map(selectorStr).mkString(", ")}")

    private def importSourceStr(expr: Tree): String =
        """ The source of a Scala import. Scala resolves an import qualifier in scope, like a
            relative Magic source `.p`, whereas Magic resolves `p` from the root. So a Scala
            import becomes relative, except that `_root_.p` becomes `p`, and that qualifiers
            starting with the standard root packages `scala`, `java` and `javax` stay absolute,
            since they are rarely shadowed.
        """
        match expr:
        case Select(Ident(nme.ROOTPKG), _) as expr: nameStr(expr)
        case Select(qual, _) as expr: importSourceStr(qual) + "." + nameStr(expr)
        case Ident(name) as expr:
            if name == nme.scala or name.toString == "java" or name.toString == "javax": nameStr(expr)
            else: "." + nameStr(expr)
        case _: qualStr(expr)

    private def expr2str(t: Tree): String = expr(t).text

    private def isQualId(t: Tree): Boolean =
        """ Is `t` a qualified identifier `id {'.' id}`, as required after `import`?"""
        match t:
        case Ident(_): True
        case Select(qual, _): isQualId(qual)
        case _: False

    private def qualStr(t: Tree): String =
        """ A path that might be relative, i.e. start with `Select(EmptyTree, _)`"""
        match t:
        case Select(qual, name) as t: (if qual.isEmpty: "" else: qualStr(qual)) + "." + nameStr(t)
        case _: expr2str(t)

    # ------------- Suites and blocks ------------------------------------------

    private def blockDoc(tree: Tree, leading: List[Doc] = Nil): Doc =
        """ The statements of a block, or the expression itself if `tree` is not a block"""
        match tree:
        case Block(stats, expr):
            Doc.lines(leading :+ inStats(block = True)(statsDoc(stats :+ expr, endOf(tree))))
        case Match(EmptyTree, cases): Doc.lines(leading :+ casesDoc(cases, endOf(tree)))
        case _: Doc.lines(leading :+ stat(tree))

    private def isBlockLike(tree: Tree): Boolean =
        """ Is `tree` printed on separate lines like a block?"""
        match tree:
        case (_: Block) | Match(EmptyTree, _): True
        case _: False

    private def rhsDoc(prefix: Doc, sep: String, body: Tree, leading: List[Doc] = Nil): Doc =
        """ `prefix sep body`, where `body` goes on its own indented lines if it does not
            fit on a single line.
        """
        if not isBlockLike(body) and hasOwnLineCommentBefore(body):
            layoutRhs(prefix, sep, Doc.lines(leading :+ statsDoc(body :: Nil)), isBlock = True)
        else: layoutRhs(prefix, sep, blockDoc(body, leading), isBlockLike(body))

    private def layoutRhs(prefix: Doc, sep: String, doc: Doc, isBlock: Boolean): Doc =
        if endsInSuite(prefix):
            # After a type that ends in a suite, such as a match type, `sep` starts a new line
            inline = Doc(s"{sep} ") ~ doc
            prefix.over(if doc.isSingleLine and not isBlock and fits(inline): inline else: Doc(sep).block(doc))
        else:
            inline = prefix ~ s" {sep} " ~ doc
            if doc.isSingleLine and not isBlock and fits(inline): inline else: (prefix ~ s" {sep}").block(doc)

    private def suite(prefix: Doc, body: Tree): Doc =
        """ `prefix: body`. A body that is preceded by a comment on its own line is printed
            as a statement on the next line, which receives the comment.
        """
        if not isBlockLike(body) and hasOwnLineCommentBefore(body):
            return colon(prefix).block(statsDoc(body :: Nil))
        doc = blockDoc(body)
        inline = colon(prefix) ~ " " ~ doc
        if doc.isSingleLine and not isBlockLike(body) and fits(inline): inline
        else: colon(prefix).block(doc)

    private def fits(doc: Doc): Boolean =
        """ Does the last line of `doc` fit within the maximal line width?
            Always true if lines cannot be broken.
        """
        not breaksAllowed or doc.lastWidth <= MaxLineWidth

    # ------------- Expressions, patterns, and types ---------------------------

    private def commaSep(docs: List[Doc], sep: String = ", "): Doc =
        if docs.isEmpty: Doc("") else: docs.reduceLeft((a, b) => a ~ sep ~ b)

    private def argsDoc(args: List[Tree], `using`: Boolean): Doc =
        """ `(args)`. An argument that spans several lines ends in an indented suite.
            The remaining arguments or the closing parenthesis follow on the next line:

                f(key, local:
                    val y = g(key)
                    y + 1
                , other)
        """
        noBreaks:
            var doc := Doc(if `using`: "(using " else: "(")
            for (arg, i) in args.zipWithIndex:
                sep = if i == 0: "" else: ", "
                doc := if endsInSuite(doc): doc.over(Doc(sep) ~ argDoc(arg)) else: doc ~ sep ~ argDoc(arg)
            if endsInSuite(doc): doc.over(Doc(")")) else: doc ~ ")"

    private def argDoc(arg: Tree): Doc =
        """ An argument in parentheses. A Scala lambda that spans several lines is
            printed with its body as a suite, and other Scala arguments that span
            several lines are wrapped in `local:`, except for the values of named
            arguments, which follow `name =` on indented lines.
        """
        match arg:
        case NamedArg(_, Match(EmptyTree, _) as value) as arg if not inPattern and not inType:
            Doc(nameStr(arg) + " = local:").block(blockDoc(value))
        # a partial function
        case Match(EmptyTree, _) if not inPattern and not inType: Doc("local:").block(blockDoc(arg))
        case NamedArg(_, value) as arg if fromScala and not inPattern and not inType:
            prefix = nameStr(arg) + " ="
            doc = elemExprCore(value)
            if doc.isSingleLine and not hasStats(value): Doc(prefix + " ") ~ doc
            else: multiLineArgDoc(value, doc, Doc(prefix + " "), t => Doc(prefix).block(blockDoc(t)))
        case _:
            doc = elemExprCore(arg)
            if doc.isSingleLine and not hasStats(arg) or not fromScala or inPattern or inType: doc
            else: multiLineArgDoc(arg, doc)

    private def multiLineArgDoc(arg: Tree, doc: Doc, prefix: Doc = Doc(""), block: Tree => Doc = localDoc): Doc =
        """ `prefix arg` for a Scala argument `arg` other than a named argument, whose printed
            form `doc` spans several lines. `block` prints `arg` as a block that ends in
            a suite.
        """
        match arg:
        case Function(_, body) if not arg.isInstanceOf[WildcardFunction] and (endsInSuite(doc) or isMultiLineCall(body, blockDoc(body))):
            prefix ~ doc
        case (_: Apply) if not endsInSuite(doc): prefix ~ doc  # a call with one argument per line
        case New(_: Template) if endsInSuite(doc): prefix ~ doc  # `new C:` and a template body
        case Match(selector, cases) as tree if not selector.isEmpty:
            #[ `match x:` with indented cases ]# prefix ~ matchDoc(if tree.isInline: "inline match" else: "match", selector, cases, endOf(tree), casesIndented = True)
        case (_: Typed) | (_: Bind) | (_: Annotated): untranslatable(arg)
        case _: block(arg)

    private def typ(tree: Tree): Doc = inMode(pattern = inPattern, tpe = True)(noBreaks(expr(tree)))

    private def pat(tree: Tree): Doc =
        """ A pattern, or an expression that is followed by more text on the same line"""
        tree1 = if fromScala: bindKeywordVars(tree) else: tree
        inMode(pattern = True, tpe = False)(noBreaks(expr(tree1)))

    private def defPat(tree: Tree): Doc =
        """ The pattern of a `val` or `var` definition"""
        saved = inDefPattern
        inDefPattern := True
        try: pat(tree)
        finally: inDefPattern := saved

    private def bindKeywordVars(tree: Tree): Tree =
        """ Rewrites pattern variables whose names are keywords in Magic, such as `from`,
            to binds of `_`. A backquoted name in a pattern is a stable identifier, so
            `` case Pour(`from`, to) `` would not bind `from`, but `` case Pour(_ as `from`, to) ``
            does. A typed variable `from: T` becomes `` (_: T) as `from` ``. An operand of an
            infix pattern is parenthesized, as in `` (_ as `from`) :: rest ``.
        """
        witness val given_SourceFile: util.SourceFile = tree.source

        def isKeywordVar(id: Ident) =
            untpd.isVarPattern(id) and not isWildcard(id.name) and not isScalaSelf(id.name)
            and needsBackquotes(id.name)

        def wildcard(span: util.Spans.Span) = Ident(nme.WILDCARD).withSpan(span)

        def operand(t: Tree) =
            match bindKeywordVars(t):
            case (t1: Bind) if t1 is not t: Parens(t1).withSpan(t1.span)
            case t1: t1

        match tree:
        case (id: Ident) if isKeywordVar(id): Bind(id.name, wildcard(id.span)).withSpan(id.span)
        case Typed(id: Ident, tpt) as tree if isKeywordVar(id):
            Bind(id.name, Parens(cpy.Typed(tree)(wildcard(id.span), tpt)).withSpan(tree.span)).withSpan:
                tree.span
        case Apply(fn, args) as tree: cpy.Apply(tree)(fn, args.mapConserve(bindKeywordVars))
        case Bind(name, body) as tree: cpy.Bind(tree)(name, bindKeywordVars(body))
        case Alternative(alts) as tree: cpy.Alternative(tree)(alts.mapConserve(bindKeywordVars))
        case Parens(t) as tree: cpy.Parens(tree)(bindKeywordVars(t))
        case Tuple(ts) as tree: cpy.Tuple(tree)(ts.mapConserve(bindKeywordVars))
        case InfixOp(l, op, r) as tree: cpy.InfixOp(tree)(operand(l), op, operand(r))
        case _: tree

    private def prefixExpr(tree: Tree): Doc = singleLine(tree, noBreaks(expr(tree)))

    private def selectDoc(qual: Tree, sel: String): Doc =
        """ `qual` followed by `sel`. If `qual` is a call that spans several lines, ending in
            a suite, `sel` goes on a continuation line at the indentation of `qual`:

                xs.collect:
                    case (x: Int): x
                .toSet
        """
        qual1 =
            match qual:
            case Parens(New(_: Template) as t) if fromScala: t  # `(new C { ... }).f`
            case _: qual

        qualDoc = noBreaks(expr(qual1))
        if fromScala and not isCall(qual1) and not qualDoc.isSingleLine:
            # a block or another multi-line tree is a `local:` suite, followed by `.f`
            inner =
                match qual1:
                case Parens(t): t
                case _: qual1

            match inner:
            case InterpolatedString(id, _) if isRawString(id): qualDoc ~ sel  # a multi-line `r` string
            case (_: InterpolatedString) | (_: Literal) | Match(EmptyTree, _): untranslatable(qual1)
            case _ if isAscription(inner): untranslatable(qual1)
            case _: localDoc(inner).over(Doc(sel))
        else if endsInSuite(qualDoc): qualDoc.over(Doc(sel))
        else if isNewWithoutArgs(qual1): Doc("(") ~ qualDoc ~ ")" ~ sel
        else: qualDoc ~ sel
        # not `new C.f`

    private def isNewWithoutArgs(tree: Tree): Boolean =
        """ Is `tree` printed as `new C`, which a selection `.f` would continue as the type `C.f`?
            This is the case for a Scala `new C` or `new C()`, but not for `new C(x)`.
        """
        match tree:
        case (_: New): True
        case Apply(fn, Nil): isNewSelect(fn)
        case _: False

    private def funDoc(fn: Tree): Doc =
        """ `fn`, followed on the same line by arguments or type arguments"""
        doc = callDoc(fn)
        if endsInSuite(doc): singleLine(fn, doc) else: doc

    private def callDoc(tree: Tree): Doc =
        """ `tree`, which is continued by a selection or arguments. If `tree` is a call,
            it can span several lines.
        """
        doc = noBreaks(expr(tree))
        if isCall(tree): doc else: singleLine(tree, doc)

    private def isCall(tree: Tree): Boolean =
        """ Is `tree` a call, a selection, or an instance creation with a template body,
            after which a continuation line `.f` is a selection on `tree`? After other trees
            that span several lines, such as blocks, it would be a selection on their
            last expression.
        """
        match tree:
        case Apply(fn, _): not isNewSelect(fn)
        case Select(qual, _): not qual.isEmpty
        case (_: TypeApply): True
        case New(_: Template): True
        case _: False

    private def endsInSuite(doc: Doc): Boolean = doc.lastIndent > 0
    """ Does `doc` end in an indented suite? Otherwise, it ends in a line at its
        own indentation, which can be continued.
    """

    private def singleLine(tree: Tree, doc: Doc): Doc =
        """ `doc`, the printed `tree`, in a position where Magic expects a single line.
            A multi-line Scala tree, such as a block in parentheses, has no Magic equivalent.
        """
        if fromScala and not doc.isSingleLine: untranslatable(tree)
        else if fromScala and hasStats(tree):
            # A block inside a line keeps the `val`s of its statements
            saved = keepVals
            keepVals := True
            try: noBreaks(expr(tree))
            finally: keepVals := saved
        else: doc

    private def hasStats(tree: Tree): Boolean =
        """ Is `tree` a block with statements? Even if it is printed on a single line, it
            should not appear inside a line, where `x = e` would be read as a named argument.
        """
        match tree:
        case Block(stats, _): stats.nonEmpty
        case Parens(t): hasStats(t)
        case _: False

    private def colon(doc: Doc): Doc =
        """ `doc:`. A text that ends in an operator character, such as `???` or `-`,
            is separated from the colon, since Magic would read the two as one operator.
        """
        text = doc.text

        continuesId =
            #[ `x_:` is a single identifier ]# text.lastOption.exists(Chars.isOperatorPart)
            or text.endsWith("_") and text.length > 1 and Chars.isIdentifierPart(text(text.length - 2))

        if continuesId: doc ~ " :" else: doc ~ ":"

    private def expr(tree: Tree): Doc = anchored(tree, exprCore(tree))

    private def exprCore(tree: Tree): Doc =
        match tree:
        case EmptyTree: Doc("")
        case (tree: Ident) if inType and selfAlias.contains(tree.name): Doc("self")
        case (tree: Ident): Doc(nameStr(tree))
        case _ if fromScala and isScalaOnly(tree): scalaExpr(tree)
        case Select(qual, name) as tree if inType and name.isTypeName and not qual.isEmpty and (fromScala or qual.isType):
            typeSelectDoc(tree)
        case Select(qual, name) as tree:
            if qual.isEmpty: Doc("." + nameStr(tree)) else: selectDoc(qual, "." + nameStr(tree))
        case This(qual): Doc(if qual.name.isEmpty: "self" else: s"self[{nameStr(qual)}]")
        case Super(This(qual), mix) if fromScala and not qual.name.isEmpty and not enclosingClass.contains(qual.name.toTypeName):
            untranslatable(tree)
        # `C.super` for an outer class `C`, which Magic cannot express
        case Super(_, mix):  # `C.super` for the innermost enclosing class `C` is `super`
            mixStr = if mix.name.isEmpty: "" else: s"[{nameStr(mix)}]"
            Doc(s"super{mixStr}")
        case Literal(const): Doc(literalStr(const))
        case Number(digits, kind): Doc(numberStr(digits, kind))
        case InterpolatedString(id, segments) as tree:
            if fromScala and isRawString(id) and not isTranslatableRaw(segments): untranslatable(tree)
            else: interpolated(id, segments)
        case (tree: Apply): applyDoc(tree)
        case TypeApply(fn, args): funDoc(fn) ~ "[" ~ commaSep(args.map(typeArg)) ~ "]"
        case AppliedTypeTree(tycon, args): typ(tycon) ~ "[" ~ commaSep(args.map(typeArg)) ~ "]"
        case Typed(e, tpt): ascribed(prefixExpr(e)) ~ typ(tpt)
        case NamedArg(_, arg) as tree: Doc(nameStr(tree) + " = ") ~ elemExpr(arg)
        case Assign(lhs, rhs): rhsDoc(prefixExpr(lhs), ":=", rhs)
        case InfixOp(_, op, _) as tree if op.name.isOpAssignmentName: opAssignDoc(tree)
        case InfixOp(left, op, right): infixDoc(operandDoc(left), op, magicOpPart(op, right))
        case PrefixOp(op, od):
            opText = opStr(op)
            if opText == "not": notDoc(od) else: Doc(opText) ~ prefixExpr(od)
        case PostfixOp(od, op): prefixExpr(od) ~ opStr(op)
        case Parens(t): Doc("(") ~ noBreaks(elemExpr(t)) ~ ")"
        case Tuple(ts):
            noBreaks:
                if inType:
                    elems =
                        ts.map:
                            case NamedArg(_, tpt) as t: ascribed(Doc(nameStr(t))) ~ typ(tpt)
                            case t: typ(t)

                    Doc("(") ~ commaSep(elems) ~ ")"
                else: argsDoc(ts, `using` = False)
        # elements can span several lines, like arguments
        case CollectionLiteral(PostfixFor(e, enums) :: Nil, seq):
            noBreaks(comprehensionDoc(dictItem(e), enums, seq))
        case CollectionLiteral(elems, seq):
            noBreaks:
                val (open, close) = if seq: ("[", "]") else: ("{", "}")
                Doc(open) ~ commaSep(elems.map(dictItem)) ~ close
        case SeqLiteral(elems, _): noBreaks(Doc("[") ~ commaSep(elems.map(expr)) ~ "]")
        case PostfixFor(e, enums): noBreaks(dictItem(e) ~ " " ~ commaSep(enums.map(enumDoc(_)), " "))
        case PostfixIf(e, cond, elsep): noBreaks(expr(e) ~ " if " ~ expr(cond) ~ " else " ~ expr(elsep))
        case (tree: WildcardFunction): expr(tree.body)
        case (tree: Function): if tree.isType: functionType(tree) else: lambda(tree)
        case PolyFunction(tparams, body):
            params = Doc("[") ~ commaSep(tparams.map(tp => typeParam(tp.asInstanceOf[TypeDef]))) ~ "]"
            if tree.isType: params ~ " -> " ~ typ(body) else: lambdaBody(params ~ " =>", body)
        case Block(Nil, e): expr(e)
        case (tree: Block):
            # A Scala block used as a statement is a scope of its own, as is a `local:` block
            if fromScala: localDoc(tree) else: blockDoc(tree)
        case (tree: If):
            if tree.thenp.isEmpty: checkDoc(tree) else: ifDoc(tree, if tree.isInline: "inline if" else: "if")
        case (tree: Match):
            keyword = if tree.isInline: "inline match" else: "match"
            if tree.selector.isEmpty: casesDoc(tree.cases, endOf(tree))
            else: matchDoc(keyword, tree.selector, tree.cases, endOf(tree))
        case WhileDo(cond, body): suite(condDoc("while", cond), body)
        case ForDo(GenFrom(pat, rhs, checkMode) :: Nil, body): suite(genFrom(pat, rhs, checkMode), body)
        case TryExcept(body, excepts, finalizer):
            exceptDocs =
                excepts.map:
                    case Except(tpt, id, rhs): exceptDoc(if tpt.isEmpty: Doc("") else: typ(tpt), id, rhs)

            tryDoc(body, exceptDocs, finalizer)
        case Throw(exc):
            match exc:
            case EmptyTree: Doc("raise")
            case Thicket(e :: cause :: Nil): Doc("raise ") ~ prefixExpr(e) ~ " from " ~ expr(cause)
            case e: keywordExpr("raise", e)
        case Return(e, _): if e.isEmpty: Doc("return") else: keywordExpr("return", e)
        case With(e, binding, body):
            asStr = if binding.isEmpty: "" else: s" as {expr2str(binding)}"
            suite(Doc("with ") ~ prefixExpr(e) ~ asStr, body)
        case Break(): Doc("break")
        case Continue(): Doc("continue")
        case New(impl: Template):
            parents =
                if impl.parents.isEmpty:
                    # Scala's `new { body }` takes its parent from the expected type, as Magic's
                    # `new:` does. An empty `new {}` stays `new AnyRef`, which can be written inside a line.
                    if fromScala and impl.body.isEmpty: Doc(" AnyRef") else: Doc("")
                else: Doc(" ") ~ noBreaks(commaSep(impl.parents.map(parentDoc)))

            moduleDoc(Doc("new") ~ parents, impl, owner = None, endOf(tree), isNew = True)
        case Annotated(arg, annot):
            if inType: prefixExpr(arg) ~ " " ~ annotStr(annot)
            else:
                val (base, annots) = annotatedParts(tree)
                ascribed(prefixExpr(base)) ~ annotsStr(annots)
        case As(pat, id): expr(pat) ~ s" as {nameStr(id)}"
        case Alternative(alts): commaSep(alts.map(expr), " | ")
        case Bind(_, Typed(Ident(nme.WILDCARD), tpt)) as tree: typedBind(tree, tpt)
        case Bind(name, body) as tree:  # `_ @ p`
            if name == nme.WILDCARD: expr(body) else: expr(body) ~ s" as {nameStr(tree)}"
        # Types
        case SetTypeTree(elems): Doc("{") ~ commaSep(elems.map(typ)) ~ "}"
        case Retains(tpt, capset): typ(tpt) ~ "^" ~ typ(capset)
        case ReadOnly(ref): expr(ref) ~ ".rd"
        case Only(ref, qualid): expr(ref) ~ ".only[" ~ qualStr(qualid) ~ "]"
        case Exclude(ref, qualid): expr(ref) ~ ".exclude[" ~ qualStr(qualid) ~ "]"
        case UseRef(ref, initially): typ(ref) ~ (if initially: " initially" else: "")
        case ImpureByNameTypeTree(tpt): Doc("=> ") ~ typ(tpt)
        case ByNameTypeTree(CapturesAndResult(refs, tpt)):
            Doc("->{") ~ commaSep(refs.map(typ)) ~ "} " ~ typ(tpt)
        case ByNameTypeTree(tpt): Doc(if scalaArrowsAreImpure: "=> " else: "-> ") ~ typ(tpt)
        case TypeBoundsTree(_, _, _):
            Doc(if inPattern and not inDefPattern: "_" else: "?") ~ boundsDoc(tree)
        case RefinedTypeTree(prefix, Nil) if fromScala: #[ Scala's `T {}` or `{}` ]# if prefix.isEmpty: Doc("AnyRef") else: typ(prefix)
        case RefinedTypeTree(prefix, decls):
            prefixDoc =
                match prefix:
                case Typed(id: Ident, tpt): ascribed(Doc(nameStr(id))) ~ typ(tpt)
                case EmptyTree if fromScala: Doc("_: AnyRef")  # Scala's `{ decls }`
                case tpt: Doc("_: ") ~ typ(tpt)

            # `self` in a refinement refers to the refinement, not to the enclosing class
            savedAlias = selfAlias
            selfAlias := `None`

            declDocs =
                try: decls.map(stat(_))
                finally: selfAlias := savedAlias

            if declDocs.length == 1 and declDocs.head.isSingleLine:
                Doc("{") ~ prefixDoc ~ " with " ~ declDocs.head ~ "}"
            else: (Doc("{") ~ prefixDoc ~ " with:").block(Doc.lines(declDocs)).over(Doc("}"))
        case MatchTypeTree(_, selector, cases):
            (Doc("match ") ~ typ(selector) ~ ":").block(Doc.lines(cases.map(typeCaseDef)))
        case SingletonTypeTree(ref): expr(ref)
        case (tree: TypeTree): Doc("")
        case Thicket(trees): commaSep(trees.map(expr))
        case _:
            if fromScala: untranslatable(tree)
            else: Doc(scalaPrinter.toTextAsScala(tree).mkString(Int.MaxValue))

    private def elemExpr(tree: Tree): Doc = singleLine(tree, elemExprCore(tree))
    """ An element of parentheses or an argument, where ascriptions need no parentheses"""

    private def elemExprCore(tree: Tree): Doc =
        match tree:
        case Typed(e, _) if fromScala and inPattern and not isSpread(tree) and not e.isInstanceOf[Ident]:
            untranslatable(tree)
        # only variables can be typed in Magic patterns
        case Typed(e, tpt) if fromScala and not isSpread(tree):
            ascribed(prefixExpr(beforeColon(e))) ~ typ(tpt)
        case Bind(_, Typed(Ident(nme.WILDCARD), tpt)) as tree if fromScala and not isSpread(tree):
            typedBind(tree, tpt)
        case Annotated(_, _) if fromScala and not inType:
            val (base, annots) = annotatedParts(tree)
            ascribed(prefixExpr(beforeColon(base))) ~ annotsStr(annots)
        case _: expr(tree)

    private def annotatedParts(tree: Tree): (Tree, List[Tree]) =
        """ The expression `e` and the annotations `a1, ..., an` of an annotated expression
            `e: @a1 ... @an`, which is a nesting of `Annotated` trees.
        """
        match tree:
        case Annotated(arg, annot):
            val (base, annots) = annotatedParts(arg)
            (base, annots :+ annot)
        case _: (tree, Nil)

    private def annotsStr(annots: List[Tree]): String = annots.map(annotStr).mkString(" ")

    private def typedBind(tree: Bind, tpt: Tree): Doc =
        """ `x: T`, the pattern `Bind(x, Typed(_, T))`"""
        mods = if tree.mods.`is`(Given): "witness " else: ""
        ascribed(Doc(mods + nameStr(tree))) ~ typ(tpt)

    private def infixDoc(leftDoc: Doc, op: Ident, opPart: Doc): Doc =
        """ `left op right`, where `leftDoc` is the printed left operand, and `opPart`
            is `op right`. An operand that spans several lines ends in a suite. An operator
            that follows such an operand starts a continuation line at the indentation of
            the expression:

                a - xs.matchWith:
                    case c: d
                - 3

            A logical operator also starts a continuation line if the operation does not
            fit on one line.
        """
        inline = leftDoc ~ " " ~ opPart
        opText = opStr(op)
        isLogical = opText == "and" or opText == "or"
        if not endsInSuite(leftDoc) and (fits(inline) or not isLogical): inline else: leftDoc.over(opPart)

    private def magicOpPart(op: Ident, right: Tree): Doc =
        """ `op right` for an infix operation in Magic. A right operand that would need
            parentheses comes from a suite `op: right` in the source.
        """
        opText = opStr(op)

        fromSuite =
            isBlockLike(right)
            or (operand(right, infixPrec(op), isLeft = False, op.name.isRightAssocOperatorName) is not right)

        if fromSuite: suite(Doc(opText), right) else: Doc(s"{opText} ") ~ noBreaks(expr(right))

    private def scalaOpPart(op: Ident, right: Tree): Doc =
        """ `op right` for a Scala infix operation. A block operand that spans several lines
            is a suite after a logical operator, and a `local:` block otherwise.
        """
        opText = opStr(op)
        match scalaOperand(right):
        case Left(block) if opText == "and" or opText == "or": Doc(s"{opText}:").block(blockDoc(block))
        case Left(block): Doc(s"{opText} ") ~ localDoc(block)
        case Right(doc): Doc(s"{opText} ") ~ doc

    private def operandDoc(tree: Tree): Doc =
        """ An operand of an infix operation"""
        if not fromScala: noBreaks(expr(tree))
        else:
            match scalaOperand(tree):
            case Left(block): localDoc(block)
            case Right(doc): doc

    private def scalaOperand(tree: Tree): Either[Tree, Doc] =
        """ A Scala operand that spans several lines as `Left(block)`, if it is a block or if
            it needs parentheses, where `block` is printed as the contents of a suite. Any
            other operand as `Right(doc)`, where `doc` is the printed operand.
        """
        if inType or inPattern: Right(prefixExpr(tree))
        else:
            match tree:
            case Parens(t) if not isAscription(t):
                doc = noBreaks(expr(t))
                if doc.isSingleLine: Right(anchored(tree, Doc("(") ~ doc ~ ")")) else: Left(t)
            case Block(stats, _) if stats.nonEmpty: Left(tree)
            case Match(EmptyTree, _): Right(untranslatable(tree))
            case _: Right(noBreaks(expr(tree)))

    private def localDoc(tree: Tree): Doc =
        """ `tree`, which spans several lines, as an expression that ends in a suite: a match
            `x match { cases }` as `x.matchWith:` followed by the cases, and other trees as
            a `local:` block.
        """
        match tree:
        case Match(selector, cases) as tree if fromScala and not selector.isEmpty and not tree.isInline:
            witness val given_SourceFile: util.SourceFile = tree.source
            recv = if operandPrec(selector) >= SimplePrec: selector else: Parens(selector)
            expr(Apply(Select(recv, nme.matchWith), Match(EmptyTree, cases) :: Nil).withSpan(tree.span))
        case _: Doc("local:").block(blockDoc(tree))

    private def notDoc(od: Tree): Doc =
        odDoc = expr(od)
        if odDoc.isSingleLine and not isBlockLike(od): Doc("not ") ~ odDoc else: suite(Doc("not"), od)

    private def exceptDoc(tpt: Doc, id: NameTree, rhs: Tree): Doc =
        """ `except tpt as id: rhs`, or `except: rhs` if `tpt` is empty"""
        head =
            if tpt.isEmpty: Doc("except")
            else:
                asStr = if id.name == nme.WILDCARD: "" else: s" as {nameStr(id)}"
                Doc("except ") ~ tpt ~ asStr

        suite(head, rhs)

    private def tryDoc(body: Tree, exceptDocs: List[Doc], finalizer: Tree): Doc =
        finallyDoc = if finalizer.isEmpty: Nil else: suite(Doc("finally"), finalizer) :: Nil
        Doc.lines(suite(Doc("try"), body) :: exceptDocs ++ finallyDoc)

    private def typeArg(arg: Tree): Doc =
        match arg:
        case NamedArg(name, tpt) as arg: Doc(nameStr(arg) + " = ") ~ typ(tpt)
        case _: typ(arg)

    private def dictItem(item: Tree): Doc =
        match item:
        case Thicket(key :: value :: Nil): ascribed(expr(key)) ~ expr(value)
        case _: expr(item)

    private def genFrom(pattern: Tree, rhs: Tree, checkMode: GenCheckMode, multiLine: Boolean = False): Doc =
        caseStr = if checkMode == GenCheckMode.FilterAlways: "case " else: ""
        Doc("for " + caseStr) ~ pat(pattern) ~ " in " ~ enumRhs(generatorRhs(rhs), multiLine)

    private def genAlias(pattern: Tree, rhs: Tree, multiLine: Boolean = False): Doc =
        Doc("for ") ~ pat(pattern) ~ " = " ~ enumRhs(generatorRhs(rhs), multiLine)

    private def enumRhs(rhs: Tree, multiLine: Boolean): Doc =
        """ The right-hand side of a generator, or a guard. If `multiLine` is set, it can
            span several lines, provided it ends in a suite or is a call with one argument
            per line. Other trees that span several lines are wrapped in `local:`.
        """
        if not multiLine: prefixExpr(rhs)
        else:
            doc = withBreaks(expr(rhs))
            if doc.isSingleLine or endsInSuite(doc) or isMultiLineCall(rhs, doc): doc
            else if fromScala:
                localDoc:
                    match rhs:
                    case Parens(t): t
                    case _: rhs
            else: doc

    private def comprehensionDoc(elemDoc: Doc, enums: List[Tree], seq: Boolean): Doc =
        """ A list, set, or dictionary comprehension `open elem enums close`. If an
            enumerator spans several lines, the element and each enumerator are on lines
            of their own, followed by `close`:

                [sym
                for bc in site.baseClasses
                for sym in bc.decls.filter: sym =>
                    ...
                ]
        """
        val (open, close) = if seq: ("[", "]") else: ("{", "}")
        enumDocs = enums.map(enumDoc(_, multiLine = True))
        if enumDocs.forall(_.isSingleLine): Doc(open) ~ elemDoc ~ " " ~ commaSep(enumDocs, " ") ~ close
        else: Doc.lines((Doc(open) ~ elemDoc) :: enumDocs ::: Doc(close) :: Nil)

    private def keywordExpr(keyword: String, e: Tree): Doc =
        """ `keyword expr`, or `keyword: block` if `expr` spans several lines"""
        doc = expr(e)
        inline = Doc(keyword + " ") ~ doc
        if doc.isSingleLine and not isBlockLike(e) and fits(inline): inline else: suite(Doc(keyword), e)

    private def applyDoc(tree: Apply): Doc =
        val Apply(fn, args) = tree

        fnDoc =
            match fn:
            case Select(New(tpt), nme.CONSTRUCTOR): Doc("new ") ~ typ(tpt)
            case Apply(fn1, args1) if fromScala and isNewSelect(fn1):
                # In `new C(...)(...)`, the second argument list follows the closing parenthesis.
                # An empty first argument list is kept, as in `new C()(using x)`.
                doc = noBreaks(expr(fn))
                if endsInSuite(doc): untranslatable(fn)
                else if args1.isEmpty: doc ~ "()"
                else: doc
            case (_: Apply) if fromScala:
                # In `f {...} {...}`, the second argument list follows `.apply` on a
                # continuation line
                doc = callDoc(fn)
                if endsInSuite(doc): doc.over(Doc(".apply")) else: doc
            case _: funDoc(fn)

        if args.isEmpty and isNewSelect(fn): fnDoc
        else:
            inline = fnDoc ~ argsDoc(args, isUsing(tree))
            canBeSuite = not isUsing(tree) and not inPattern and not inType and not isNewSelect(fn)
            match args:
            case arg :: Nil if canBeSuite and isSuiteable(arg) and (isSuiteArg(arg) or not fits(inline)):
                match arg:
                case Function(params, body) if not arg.isInstanceOf[WildcardFunction]:
                    lambdaBody(colon(fnDoc) ~ " " ~ lambdaHead(params), body, callInline = False)
                case _: colon(fnDoc).block(blockDoc(arg))
            case arg :: Nil if not fits(inline) and inline.isSingleLine:
                # A long argument, such as `name = g(a)(b, c)`, spans several lines
                argDoc1 = withBreaks(argDoc(arg))
                if argDoc1.isSingleLine: inline
                else: fnDoc ~ (if isUsing(tree): "(using " else: "(") ~ argDoc1 ~ ")"
            case _ :: _ :: _ if not fits(inline) and inline.isSingleLine:
                # one argument per line
                argDocs = args.map(arg => noBreaks(elemExpr(arg)))
                argsPerLine(fnDoc, argDocs, isUsing(tree))
            case _ :: _ :: _ if not inline.isSingleLine and not inPattern and not inType:
                # Some arguments span several lines. They are printed one per line if none of
                # them ends in a suite, and if an argument other than the last spans several
                # lines or the first line would be too long.
                # Named arguments that span several lines are always printed one per line.
                argDocs = args.map(arg => noBreaks(argDoc(arg)))
                multiLineArgs = argDocs.dropWhile(_.isSingleLine)

                hasMultiLineNamedArg =
                    args.lazyZip(argDocs).exists((arg, doc) => arg.isInstanceOf[NamedArg] and not doc.isSingleLine)

                if hasMultiLineNamedArg or not argDocs.exists(endsInSuite) and (multiLineArgs.length > 1 or inline.firstWidth > MaxLineWidth):
                    argsPerLine(fnDoc, argDocs, isUsing(tree))
                else: inline
            case _: inline

    private def argsPerLine(fnDoc: Doc, argDocs: List[Doc], isUsing: Boolean): Doc =
        """ `fn(` followed by the arguments on separate lines, separated by `,`, and `)`.
            An argument that follows an argument ending in a suite starts with `, `.
        """
        open = Doc(if isUsing: "(using" else: "(")

        lines =
            argDocs.zipWithIndex.map: (doc, i) =>
                line = if i > 0 and endsInSuite(argDocs(i - 1)): Doc(", ") ~ doc else: doc
                if i < argDocs.length - 1 and not endsInSuite(doc): line ~ "," else: line

        fnDoc ~ open.over(Doc.lines(lines).indented).over(Doc(")"))

    private def isSuiteable(arg: Tree): Boolean =
        """ Can `arg` be written as a trailing suite `f: arg` and parse to the same tree?"""
        match arg:
        case (_: NamedArg) | (_: Typed) | (_: PostfixFor) | (_: Annotated): False
        case PrefixOp(op, _): op.name != nme.raw.STAR and op.name != tpnme.raw.STAR
        case _: True

    private def isSuiteArg(arg: Tree): Boolean =
        """ Is `arg` printed as a trailing suite `f: arg`?"""
        match arg:
        case Function(_, body) if not arg.isInstanceOf[WildcardFunction] and not arg.isType:
            body.isInstanceOf[Block] or not expr(body).isSingleLine
        case Match(EmptyTree, _) | (_: Block): True
        case _: not expr(arg).isSingleLine

    private def lambdaHead(params: List[Tree]): Doc =
        isContext =
            params.exists:
                case (param: ValDef): param.mods.`is`(Given)
                case _: False

        paramsDoc =
            match params:
            case (param: ValDef) :: Nil if isInferred(param.tpt) and not param.mods.`is`(Erased):
                Doc(nameStr(param))
            case _:
                Doc("(") ~ commaSep:
                    params.map:
                        case (param: ValDef):
                            erased = if param.mods.`is`(Erased): "erased " else: ""
                            typedOpt(Doc(erased + nameStr(param)), param.tpt)
                        case param: expr(param)
                ~ ")"

        paramsDoc ~ (if isContext: " ?=>" else: " =>")

    private def lambda(tree: Function): Doc = lambdaBody(lambdaHead(tree.args), tree.body)

    private def lambdaBody(head: Doc, body: Tree, callInline: Boolean = True): Doc =
        """ `head body`, or `head` followed by `body` as a suite. If `callInline` is set,
            a call with one argument per line stays on the line of `head`:

                x => f(
                    a = x,
                    b = 2
                )
        """
        doc = blockDoc(body)
        inline = head ~ " " ~ doc
        if doc.isSingleLine and not isBlockLike(body) and fits(inline): inline
        else if callInline and isMultiLineCall(body, doc) and inline.firstWidth <= MaxLineWidth: inline
        else: head.block(doc)

    private def isMultiLineCall(tree: Tree, doc: Doc): Boolean =
        """ Is `doc`, the printed `tree`, a call with one argument per line?"""
        tree.isInstanceOf[Apply] and not doc.isSingleLine and not endsInSuite(doc)

    private def functionType(tree: Function): Doc =
        arrow =
            match tree:
            case (tree: FunctionWithMods):
                if tree.mods.`is`(Impure) or scalaArrowsAreImpure: if tree.mods.`is`(Given): "?=>" else: "=>"
                else if tree.mods.`is`(Given): "?->"
                else: "->"
            case _: if scalaArrowsAreImpure: "=>" else: "->"

        params =
            match tree.args:
            case arg :: Nil if isSimpleType(arg): typ(arg)
            case args:
                Doc("(") ~ commaSep:
                    args.map:
                        case (param: ValDef):
                            erased = if param.mods.`is`(Erased): "erased " else: ""
                            ascribed(Doc(erased + nameStr(param))) ~ typ(param.tpt)
                        case arg: typ(arg)
                ~ ")"

        result =
            match tree.body:
            case CapturesAndResult(refs, res) if arrow.endsWith("->"):
                Doc(s" {arrow}{{") ~ commaSep(refs.map(typ)) ~ "} " ~ typ(res)
            case res: Doc(s" {arrow} ") ~ typ(res)

        params ~ result

    private def isSimpleType(tpt: Tree): Boolean =
        """ Can `tpt` be the parameter type of a function type without enclosing parentheses?"""
        match tpt:
        case (_: Ident) | (_: Select) | (_: AppliedTypeTree) | (_: Retains) | (_: PostfixOp) | (_: SetTypeTree) | (_: RefinedTypeTree) | (_: Annotated) | (_: InfixOp):
            True
        case _: False

    private def isRawString(id: TermName): Boolean = id == nme.r or fromScala and id == nme.raw_
    """ Is `id` the interpolator of a Magic `r` string or of a Scala `raw` string, which
        is printed as an `r` string? The text of `r` strings is printed as is.
    """

    private def stringParts(segments: List[Tree]): List[String] =
        """ The literal parts of an interpolated string"""
        segments.collect:
            case Thicket(Literal(Constant(str: String)) :: _): str
            case Literal(Constant(str: String)): str

    private def isMultiLineRaw(segments: List[Tree]): Boolean =
        """ Does a Scala `raw` string need to be a triple-quoted `r` string?"""
        stringParts(segments).exists(_.exists(ch => ch == c'"' or ch == c'\n'))

    private def isTranslatableRaw(segments: List[Tree]): Boolean =
        " Can the Scala `raw` string with the given segments be printed as an `r` string?\n Its text is printed as is, so it cannot contain control characters other than\n newlines and tabs, nor `\"\"\"`. A triple-quoted `r` string must not start with a\n blank line, since Magic would then trim the indentation of its lines."
        parts = stringParts(segments)
        text = parts.mkString

        def startsWithBlankLine =
            first = parts.headOption.getOrElse("")
            i = first.indexWhere(ch => not Chars.isWhitespace(ch) or ch == c'\n')
            i >= 0 and first(i) == c'\n'

        not text.exists(ch => ch != c'\n' and ch != c'\t' and (ch < c' ' or Character.isISOControl(ch))) and not text.contains("\"\"\"")
        and not (isMultiLineRaw(segments) and startsWithBlankLine)

    private def interpolated(name: TermName, segments: List[Tree]): Doc =
        """ The interpolated string `name"..."`. A splice that spans several lines is laid
            out as a doc of its own, so that the text after it continues on the splice's
            last line.
        """
        isRaw = isRawString(name)
        quote = if isRaw and isMultiLineRaw(segments): "\"\"\"" else: "\""
        var doc := Doc((if isRaw: "r" else: nameStr(name)) + quote)
        sb = StringBuilder()

        def addString(str: String) =
            var i := 0
            while i < str.length:
                ch = str(i)
                sb.append:
                    match ch:
                    case c'{{': "{{"
                    case c'}}': "}}"
                    case _ if isRaw: ch.toString
                    case c'\\' if fromScala and i + 1 < str.length:
                        # Scala keeps escapes in interpolated strings unprocessed
                        i += 1
                        if str(i) == c's': " " else: "\\" + str(i)  # Magic has no `\s` escape
                    case _: escaped(ch)
                i += 1

        # Append the text read so far to `doc`. The lines of a multi-line `r` string
        # are printed as they are, without indentation.
        def flushString() =
            val first :: rest = (sb.toString.split("\n", -1).toList: @unchecked)
            doc := rest.foldLeft(doc ~ first)((d, line) => d.over(Doc.raw(line)))
            sb.clear()

        for segment in segments:
            match segment:
            case Thicket((Literal(Constant(str: String)) as lit) :: e :: Nil):
                addString(str)
                flushString()
                doc := doc ~ "{" ~ noBreaks(expr(e)) ~ "}"
            case Literal(Constant(str: String)): addString(str)
            case _: ()
        sb.append(quote)
        flushString()
        doc

    private def ifDoc(tree: If, keyword: String): Doc =
        """ `keyword cond: thenp`, followed by the else part of `tree` if it has one. If it
            has one and `thenp` ends in an `if` without `else`, `thenp` is a block on its own
            lines, since in `if a: if b: x` followed by `else: y` on the next line, the `else`
            would belong to `if b`.
        """
        val If(cond, thenp, elsep) = tree

        def endsInIfWithoutElse(t: Tree): Boolean =
            match t:
            case If(_, _, EmptyTree): True
            case If(_, _, e): endsInIfWithoutElse(e)
            case Parens(t): endsInIfWithoutElse(t)
            case Block(Nil, e): endsInIfWithoutElse(e)
            case _: False

        head =
            if not elsep.isEmpty and endsInIfWithoutElse(thenp):
                colon(condDoc(keyword, cond)).block(blockDoc(thenp))
            else: suite(condDoc(keyword, cond), thenp)

        match elsep:
        case EmptyTree: head
        case (elsep: If) if not elsep.isInline and not elsep.thenp.isEmpty:
            head.over(ifDoc(elsep, "else if"))
        case _:
            elseDoc = suite(Doc("else"), elsep)
            inline = head ~ " " ~ elseDoc
            if head.isSingleLine and elseDoc.isSingleLine and keyword != "else if" and fits(inline): inline
            else: head.over(elseDoc)

    private def condDoc(keyword: String, cond: Tree): Doc =
        """ `keyword cond`, which is followed by a colon. A condition that spans several
            lines is a suite of its own: `keyword:`, followed by the indented condition,
            and a line consisting of the colon.
        """
        cond1 =
            match cond:
            case Parens(t) if fromScala and not isAscription(t): t
            case _: cond

        if noBreaks(expr(cond1)).isSingleLine: Doc(keyword + " ") ~ noBreaks(prefixExpr(cond))
        else: Doc(keyword + ":").block(noBreaks(blockDoc(cond1))).over(Doc(""))

    private def checkDoc(tree: If): Doc =
        """ A statement-level check `if cond [else elsep]`"""
        head = Doc("if ") ~ prefixExpr(tree.cond)
        if tree.elsep.isEmpty: head
        else:
            elseDoc = suite(Doc("else"), tree.elsep)
            if elseDoc.isSingleLine: head ~ " " ~ elseDoc else: head.over(elseDoc)

    private def matchDoc(keyword: String, selector: Tree, cases: List[CaseDef], end: Int, casesIndented: Boolean = False): Doc =
        """ `keyword selector:` followed by the cases. Cases are aligned with
            the line that contains `keyword`, except for sub-matches.
        """
        head = colon(condDoc(keyword, beforeColon(selector)))
        caseDocs = casesDoc(cases, end)
        head.over(if casesIndented: caseDocs.indented else: caseDocs)

    private def caseDef(tree: CaseDef): Doc =
        """ A case clause. A guard that spans several lines is a suite after `if`,
            followed by `:` and the body on the line after the suite:

                case (x: B) if:
                    atPhase(p):
                        val y = f(x)
                        y > 0
                : g(x)
        """
        val CaseDef(_, guard, body) = tree
        patDoc = Doc("case ") ~ pat(tree.pat)
        guardDoc = if guard.isEmpty: Doc("") else: noBreaks(expr(guard))
        match body:
        case (body: SubMatch):
            head = if guard.isEmpty: patDoc else: patDoc ~ " if " ~ singleLine(guard, guardDoc)
            head ~ " if " ~ matchDoc("match", body.selector, body.cases, endOf(body), casesIndented = True)
        case _ if guardDoc.isSingleLine:
            suite(if guard.isEmpty: patDoc else: patDoc ~ " if " ~ guardDoc, body)
        case _: (patDoc ~ " if:").block(blockDoc(guard)).over(suite(Doc(""), body))

    private def typeCaseDef(tree: CaseDef): Doc =
        val CaseDef(pat, _, body) = tree
        Doc("case ") ~ ascribed(inMode(pattern = True, tpe = True)(expr(pat))) ~ typ(body)

    # ------------- Translation from Scala -------------------------------------

    private def inBraces(str: String): String = s"{{{{<{str}>}}}}"
    private def inComment(str: String): String = s"#[{str}]#"

    private def untranslatable(tree: Tree): Doc =
        """ `tree` in Scala syntax, enclosed in `{{<` and `>}}`"""
        lines =
            if tree.span.exists:
                # The original source text, with continuation lines indented relative to the first line
                source = tree.source
                start = tree.span.start
                indent = start - source.startOfLine(start)
                text = source.textContent.substring(start, tree.span.end).nn
                ls = text.split("\n").toList
                ls.head :: ls.tail.map(line => line.drop(indent `min` line.takeWhile(_ == c' ').length))
            else: scalaPrinter.toTextAsScala(tree).mkString().split("\n").toList

        doc =
            if lines.length == 1: Doc(inBraces(lines.head))
            else:
                docs = Doc("{{<" + lines.head) :: lines.tail.init.map(Doc(_)) ::: Doc(lines.last + ">}}") :: Nil
                docs.reduceLeft(_.over(_))

        if tree.span.exists: verbatim(tree, doc) else: doc

    private def scalaArrowsAreImpure: Boolean = fromScala and not Feature.pureFunsEnabled
    """ Under Scala's default language settings, `=>` is the only function arrow,
        which corresponds to an impure `=>` in Magic.
    """

    private def isTranslatableDef(tree: MemberDef): Boolean =
        """ Can `tree` be printed as a Magic definition?"""
        match tree:
        case (tree: DefDef) if tree.name == nme.CONSTRUCTOR: False  # secondary constructor
        case (tree: TypeDef) if tree.mods.`is`(Given): False  # a given class `ScalaNormalizer` kept
        case _: True

    private def isLogicalOp(op: Ident, name: Name): Boolean =
        """ Is `op` the Scala operator `name` (`&&` or `||`) with its standard meaning,
            so that it can be translated to `and` or `or`?
        """
        not inType and op.name == name
        and not logicalOpScopes.exists((n, span) => n == name and span.contains(op.span))

    private def isReferenceComparison(op: Ident): Boolean =
        """ Is `op` the Scala reference comparison `eq` or `ne`, which can be translated
            to `is` or `is not`?
        """
        not inType and (op.name == nme.eq or op.name == nme.ne)

    private def scalaOpStr(op: Ident): String =
        """ A Scala operator. `&&` and `||` become `and` and `or`, unless they are
            defined in an enclosing scope, `eq` and `ne` become `is` and `is not`, and
            other alphanumeric operators are backquoted.
        """
        name = op.name
        if isLogicalOp(op, nme.ZAND): "and"
        else if isLogicalOp(op, nme.ZOR): "or"
        else if isReferenceComparison(op): if name == nme.eq: "is" else: "is not"
        else if Chars.isScalaLetter(name.firstCodePoint): s"`{name}`"
        else: nameStr(op)

    private def isSpread(tree: Tree): Boolean =
        match tree:
        case Typed(_, Ident(tpnme.WILDCARD_STAR)): True
        case Bind(_, Typed(Ident(nme.WILDCARD), Ident(tpnme.WILDCARD_STAR))): True
        case _: False

    private def isScalaOnly(tree: Tree): Boolean =
        """ Is `tree` a Scala tree that has a different Magic representation?"""
        match tree:
        case (_: Typed) | (_: InfixOp) | (_: PostfixOp) | (_: ParsedTry) | (_: ForDo) | (_: ForYield) | (_: SingletonTypeTree) | Match(EmptyTree, _):
            True
        case Bind(_, _: Typed): True
        case Literal(const):
            # Long and float literals are translated to `123` and `(1.5: Float)`, which are
            # not the same in literal types. Character literals `c'x'` are not types.
            inType and (const.tag == LongTag or const.tag == FloatTag or const.tag == CharTag)
        case PrefixOp(op, _): op.name == nme.raw.BANG
        case Annotated(_, annot): not inType or capturesDoc(annot).isDefined
        case _: False

    private def scalaExpr(tree: Tree): Doc =
        """ The Magic translation of a Scala tree for which `isScalaOnly` is true"""
        match tree:
        case Typed(e, _) if isSpread(tree):
            e1 = if operandPrec(e) < SimplePrec: Parens(e)(using e.source) else: e
            Doc("*") ~ prefixExpr(e1)
        case (tree: Bind) if isSpread(tree): Doc("*" + nameStr(tree))
        case (_: Typed) | (_: Bind): Doc("(") ~ noBreaks(elemExpr(tree)) ~ ")"
        case Annotated(parent, annot):
            if inType: typ(parent) ~ capturesDoc(annot).get else: Doc("(") ~ noBreaks(elemExpr(tree)) ~ ")"
        case InfixOp(left, op, right) if not inType and op.name == nme.PUREARROW:
            # `->` is a Magic keyword, so `a -> b` is the pair `(a, b)`, whose elements are
            # printed like arguments. For instance, a partial function becomes a `local:` block.
            expr(Tuple(left :: right :: Nil)(using tree.source).withSpan(tree.span))
        case InfixOp(_, op, _) as tree if op.name.isOpAssignmentName: opAssignDoc(tree)
        case InfixOp(left, op, right) as tree if not op.name.isOperatorName and not inType and not inPattern and partialFunction(right).isDefined:
            # `xs collect { case ... }` is `xs.collect:` followed by the cases
            recv = if operandPrec(left) >= SimplePrec: left else: Parens(left)(using left.source)
            fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
            expr(Apply(fn, partialFunction(right).get :: Nil)(using tree.source).withSpan(tree.span))
        case InfixOp(left, op, right) as tree if not op.name.isOperatorName and not op.name.isRightAssocOperatorName and not inType and not inPattern and multiLineLambda(right).isDefined:
            # `xs map { x => ... }` is `xs.map: x =>` followed by the body. As the operand of
            # an infix call, the lambda would be in a `local:` block, whose type parameter
            # keeps the lambda's result type from being inferred.
            recv = if operandPrec(left) >= SimplePrec: left else: Parens(left)(using left.source)
            fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
            expr(Apply(fn, multiLineLambda(right).get :: Nil)(using tree.source).withSpan(tree.span))
        case InfixOp(left, op, Tuple(args) as right) if isMultiArgTuple(right) and not inType and not inPattern and not op.name.isRightAssocOperatorName:
            # Scala's `l op (a, b)` passes two arguments, Magic's passes one tuple
            recv = if operandPrec(left) >= SimplePrec: left else: Parens(left)(using left.source)
            fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
            expr(Apply(fn, args)(using tree.source).withSpan(tree.span))
        case InfixOp(left, op, right):
            prec = infixPrec(op)
            rightAssoc = op.name.isRightAssocOperatorName
            left1 = operand(left, prec, isLeft = True, rightAssoc)
            right1 = operand(if rightAssoc: right else: tupleArg(right), prec, isLeft = False, rightAssoc)
            infixDoc(operandDoc(left1), op, scalaOpPart(op, right1))
        case PrefixOp(_, od): notDoc(od)
        case PostfixOp(od, op):  # repeated parameter type  # eta-expansion `f _` is implicit
            if inType and op.name.toTermName == nme.raw.STAR: Doc("*") ~ prefixExpr(od)
            else if op.name == nme.WILDCARD: prefixExpr(od)
            else:
                # `a op b c` is `(a op b).c`
                od1 = if operandPrec(od) < SimplePrec: Parens(od)(using od.source) else: od
                prefixExpr(od1) ~ ("." + nameStr(op))
        case ParsedTry(body, handler, finalizer) as tree:
            match handler:
            case EmptyTree if not finalizer.isEmpty: tryDoc(body, Nil, finalizer)
            case Match(EmptyTree, cases):
                heads = cases.map(exceptHead)
                if heads.forall(_.isDefined):
                    exceptDocs =
                        cases.zip(heads).map:
                            case (cdef, Some((tpt, id))): exceptDoc(tpt, id, cdef.body)
                            case _: Doc("")

                    tryDoc(body, exceptDocs, finalizer)
                else: tryDoc(body, exceptMatch(handler, cases) :: Nil, finalizer)
            case _: untranslatable(tree)
        case ForDo(enums, body): forDoDoc(enums, body)
        case ForYield(enums, e):
            elemDoc = noBreaks(expr(e))
            if elemDoc.isSingleLine: comprehensionDoc(elemDoc, enums, seq = True)
            else: traverseDoc(tree, enums, e)
        case SingletonTypeTree(ref): Doc("{") ~ expr(ref) ~ "}"
        case _: untranslatable(tree)

    private def beforeColon(tree: Tree): Tree =
        """ `tree`, which is followed by a colon, in parentheses if it is a `new`
            without a template body, since Magic would read the colon as the start of one.
        """
        def isNew(t: Tree): Boolean =
            match t:
            case Apply(fn, _): isNew(fn)
            case Select(New(_), nme.CONSTRUCTOR): True
            case New(_: Template): True
            case _: False

        if fromScala and isNew(tree): Parens(tree)(using tree.source) else: tree

    private def generatorRhs(rhs: Tree): Tree =
        """ The right-hand side of a generator, which is an OrExpr in Magic"""
        if fromScala and operandPrec(rhs) < OrPrec: Parens(rhs)(using rhs.source) else: rhs

    private def ascribed(doc: Doc): Doc = colon(doc) ~ " "
    """ `doc: `, as an ascription"""

    private def typeSelectDoc(tree: Select): Doc =
        """ A type selection `qual.T` or type projection `Q#T`. Magic writes a type
            projection as `(_: Q).T` and has no type paths that start with `self`.
            A selection `self.T` is printed as `T`.
        """
        val Select(qual, name) = tree
        if qual.isType:
            qual1 =
                match qual:
                case Parens(t): t  # any type can follow `(_:`
                case _: qual

            Doc("(_: ") ~ noBreaks(typ(qual1)) ~ ")." ~ nameStr(tree)
        else:
            qualDoc = prefixExpr(qual)
            qualStr = qualDoc.text
            if qualStr == "self": Doc(nameStr(tree)) else: qualDoc ~ ("." + nameStr(tree))

    private def infixPrec(opId: Ident): Int =
        """ The Magic precedence of a Scala infix operator, where higher binds tighter"""
        op = opId.name
        if inType: magic.Parsers.precedence(op)
        else if isLogicalOp(opId, nme.ZOR): OrPrec
        else if isLogicalOp(opId, nme.ZAND): AndPrec
        else if Tokens.symbolicCompareOperatorNames.contains(op.toTermName): ComparisonPrec
        else if isReferenceComparison(opId): ComparisonPrec
        else if op.isOpAssignmentName: LowestPrec
        else: magic.Parsers.precedence(op)

    private def operandPrec(tree: Tree): Int =
        """ The Magic precedence of a Scala operand"""
        match tree:
        case InfixOp(_, op, _): infixPrec(op)
        case PrefixOp(op, _): if op.name == nme.raw.BANG: NotPrec else: PrefixPrec
        case Block(Nil, e): operandPrec(e)
        case (_: Function) | (_: If) | (_: Match) | (_: ParsedTry) | (_: WhileDo) | (_: ForDo) | (_: Throw) | (_: Return) | (_: Assign) | (_: Block):
            LowestPrec
        case _: SimplePrec

    private def operand(tree: Tree, prec: Int, isLeft: Boolean, rightAssoc: Boolean): Tree =
        """ `tree` as an operand of an infix operator with precedence `prec`, in
            parentheses if Magic would otherwise parse it differently. Comparisons
            don't nest without parentheses since Magic chains them.
        """
        p = operandPrec(tree)

        ok =
            if prec == ComparisonPrec: p > prec
            else if prec == AndPrec or prec == OrPrec or isLeft != rightAssoc: p >= prec
            else: p > prec

        if ok: tree else: Parens(tree)(using tree.source)

    private def opAssignDoc(tree: InfixOp): Doc =
        """ The op-assignment `left op right`. As in Scala, op-assignments nest to the
            left, and their operands are TestExprs. A right operand that is not a TestExpr
            goes in parentheses, or, if it spans several lines, is printed as

                x += local:
                    ...
        """
        val InfixOp(left, op, right) = tree
        def isTestExpr(t: Tree) = operandPrec(t) > LowestPrec

        def isOpAssign(t: Tree) =
            match t:
            case InfixOp(_, op, _): op.name.isOpAssignmentName
            case _: False

        left1 =
            if not fromScala or isTestExpr(left) or isOpAssign(left): left else: Parens(left)(using left.source)

        prefix = prefixExpr(left1) ~ s" {opStr(op)} "
        if not fromScala: prefix ~ expr(right)
        else if isMultiArgTuple(right) or needsBackquotes(op.name):
            # Scala's `x += (a, b)` passes two arguments, Magic's passes one tuple.
            # A backquoted operator is not an op-assignment in Magic but an infix
            # operator with the precedence of its first character, so `` x `op=` y ``
            # would bind tighter than in Scala.
            args =
                match right:
                case Tuple(args) if isMultiArgTuple(right): args
                case _: right :: Nil

            recv = if operandPrec(left) >= SimplePrec: left else: Parens(left)(using left.source)
            fn = Select(recv, op.name)(using tree.source).withSpan(left.span.union(op.span))
            expr(Apply(fn, args)(using tree.source).withSpan(tree.span))
        else:
            right1 =
                match right:
                case Parens(t) if not isAscription(t): t
                case Block(Nil, t): t
                case _: right

            rightDoc = expr(right1)
            if isTestExpr(right1): prefix ~ rightDoc
            else:
                match right1:
                case Match(EmptyTree, _): untranslatable(tree)
                case _ if rightDoc.isSingleLine and not isBlockLike(right1): prefix ~ "(" ~ rightDoc ~ ")"
                case _: prefix ~ localDoc(right1)

    private def isMultiArgTuple(tree: Tree): Boolean =
        """ Is `tree` a Scala tuple `(a, b, ...)` that, as the operand of an infix operation,
            passes several arguments?
        """
        match tree:
        case Tuple(args): args.length > 1
        case _: False

    private def tupleArg(tree: Tree): Tree =
        """ The tuple `(a, b)` if `tree` is Scala's `((a, b))`. As the operand of an infix
            operation, Magic's `(a, b)` is one tuple argument, as Scala's `((a, b))` is.
        """
        match tree:
        case Parens(t: Tuple) if fromScala: t
        case _: tree

    private def partialFunction(tree: Tree): Option[Match] =
        """ The partial function literal `{ case ... }` that is `tree`, possibly in parentheses"""
        match tree:
        case Parens(t): partialFunction(t)
        case Block(Nil, t): partialFunction(t)
        case Match(EmptyTree, _) as m: Some(m)
        case _: `None`

    private def multiLineLambda(tree: Tree): Option[Function] =
        """ `tree` without parentheses if it is a lambda that spans several lines"""
        match tree:
        case Parens(t): multiLineLambda(t)
        case Block(Nil, t): multiLineLambda(t)
        case (fn: Function) if not fn.isInstanceOf[WildcardFunction] and not fn.isType and not expr(fn).isSingleLine:
            Some(fn)
        case _: `None`

    private def isAscription(tree: Tree): Boolean =
        """ Is `tree` printed with a colon inside parentheses?"""
        match tree:
        case (_: Typed) | Bind(_, _: Typed) | (_: Annotated): True
        case _: False

    private def exceptHead(cdef: CaseDef): Option[(Doc, NameTree)] =
        """ The head `except tpt as id` of a Scala catch case as `(tpt, id)`, or None if
            the case has no `except` equivalent, such as a case with a guard
        """
        val CaseDef(pat, guard, _) = cdef

        def typeTest(alt: Tree): Option[Tree] =
            match alt:
            case Typed(Ident(nme.WILDCARD), tpt): Some(tpt)
            case _: `None`

        def alternatives(alts: List[Tree]): Option[Doc] =
            tpts = alts.flatMap(typeTest)
            if tpts.length == alts.length: Some(commaSep(tpts.map(typ), " | ")) else: `None`

        if not guard.isEmpty: `None`
        else:
            match pat:
            case Ident(nme.WILDCARD): Some((Doc(""), Ident(nme.WILDCARD)))
            case (id: Ident): Some((Doc("Throwable"), id))
            case Typed(id: Ident, tpt): Some((typ(tpt), id))
            case Bind(_, Typed(Ident(nme.WILDCARD), tpt)) as bind: Some((typ(tpt), bind))
            case Bind(_, Alternative(alts)) as bind: alternatives(alts).map((_, bind))
            case Alternative(alts): alternatives(alts).map((_, Ident(nme.WILDCARD)))
            case _: `None`

    private def exceptMatch(handler: Tree, cases: List[CaseDef]): Doc =
        """ The Scala catch cases `cases` of `handler`, some of which have no `except`
            equivalent, as a match on the caught exception, which is raised again if no
            case matches:

                except Throwable as _ex_:
                    match _ex_:
                    case NonFatal(ex): ...
                    case _: raise

            If all cases test for the same type `T`, as in `case ex: Exception if p =>`,
            the exception caught is a `T` instead of a `Throwable`.
        """
        witness val given_SourceFile: util.SourceFile = handler.source
        exId = Ident(termName("_ex_"))

        catchesAll =
            match cases.last:
            case CaseDef(_: Ident, EmptyTree, _): True
            case _: False

        reraise = if catchesAll: Nil else: CaseDef(Ident(nme.WILDCARD), EmptyTree, Throw(EmptyTree)) :: Nil

        def testedType(cdef: CaseDef): Option[String] =
            match cdef.pat:
            case Typed(_: Ident, tpt): Some(typ(tpt).text)
            case Bind(_, Typed(Ident(nme.WILDCARD), tpt)): Some(typ(tpt).text)
            case _: `None`

        caught =
            match cases.map(testedType).distinct:
            case Some(tpe) :: Nil: tpe
            case _: "Throwable"

        exceptDoc(Doc(caught), exId, Match(exId, cases ++ reraise).withSpan(handler.span))

    private def enumDoc(enumerator: Tree, multiLine: Boolean = False): Doc =
        match enumerator:
        case GenFrom(pat, rhs, checkMode): genFrom(pat, rhs, checkMode, multiLine)
        case GenAlias(pat, rhs): genAlias(pat, rhs, multiLine)
        case guard: Doc("if ") ~ enumRhs(guard, multiLine)

    private def traverseDoc(tree: Tree, enums: List[Tree], elem: Tree): Doc =
        """ A Scala `for ... yield elem`, where `elem` spans several lines. The first
            generator `p <- xs` becomes a call of `traverse`, and the remaining enumerators
            become nested loops and conditionals, as in a `for` loop. `elem` is returned to
            the `traverse` call by `yield`:

                xs.traverse: x =>
                    if x > 0:
                        for y in ys:
                            yield:
                                ...

            A generator with a pattern other than a variable is a suite of cases, and if
            the generator filters, an element that does not match yields nothing.
        """
        witness val given_SourceFile: util.SourceFile = tree.source
        match enums:
        case GenFrom(pattern, rhs, checkMode) :: rest:
            recv = if operandPrec(rhs) >= SimplePrec: rhs else: Parens(rhs)
            yieldElem = Apply(Ident(termName("yield")), elem :: Nil)
            body = if rest.isEmpty: yieldElem else: ForDo(rest, yieldElem)

            fn =
                match pattern:
                case Ident(name): Function(ValDef(name.toTermName, TypeTree(), EmptyTree) :: Nil, body)
                case _:
                    default =
                        if checkMode == GenCheckMode.FilterAlways:
                            CaseDef(Ident(nme.WILDCARD), EmptyTree, Literal(Constant(()))) :: Nil
                        else: Nil

                    Match(EmptyTree, CaseDef(pattern, EmptyTree, body) :: default)

            expr(Apply(Select(recv, termName("traverse")), fn :: Nil).withSpan(tree.span))
        case _: untranslatable(tree)

    private def forDoDoc(enums: List[Tree], body: Tree): Doc =
        """ The enumerators of a Scala `for` loop as nested loops and conditionals"""
        match enums:
        case Nil: blockDoc(body)
        case GenAlias(pattern, rhs) :: rest:
            (Doc("val ") ~ defPat(pattern) ~ " = " ~ expr(rhs)).over(forDoDoc(rest, body))
        case enumerator :: Nil: suite(enumDoc(enumerator), body)
        case enumerator :: rest: colon(enumDoc(enumerator)).block(forDoDoc(rest, body))

    private def capturesDoc(annot: Tree): Option[Doc] =
        """ The Magic capture set of a Scala capturing type `T^{refs}` or `T^`
            with retains annotation `annot`, or None if `annot` is another annotation.
        """
        def refs(tpt: Tree): List[Tree] =
            match tpt:
            case InfixOp(left, _, right): refs(left) ++ refs(right)
            case AppliedTypeTree(_, left :: right :: Nil): refs(left) ++ refs(right)  # `untpd.makeOrType`
            case SingletonTypeTree(ref): ref :: Nil
            case _: Nil  # `Nothing` represents the empty set

        match annot:
        case Apply(TypeApply(Select(New(_), _), tpt :: Nil), Nil) if annot.hasAttachment(RetainsAnnot):
            # the annotation the Scala parser makes for a capture set `^{refs}`
            Some(Doc("^{") ~ commaSep(refs(tpt).map(expr)) ~ "}")
        case Apply(Select(New(Select(_, tpnme.retainsCap)), _), Nil): Some(Doc("^"))
        case _: `None`
end MagicPrinter

object MagicPrinter:
    case class Extensions(isExtendedElsewhere: String => Boolean, isOverriddenElsewhere: String => Boolean)
    """ What a translation of a Scala source knows about the other compilation units of
        its program: whether the class with a given name is extended in another unit,
        and whether a member with a given name is overridden in another unit. Without
        knowledge of the other units, both are assumed to be the case.
    """

    object Extensions:
        val unknown: Extensions = Extensions(_ => True, _ => True)

    private val SelfDefKey = util.Property.Key[Unit]()
    """ Marks the `val self: T` that a Scala self type is translated to, so that it is
        told apart from a Scala definition of a value named `self`.
    """

    private val LeadingDocKey = util.Property.Key[Unit]()
    """ Marks a definition whose docstring is printed at the start of its body"""

    private object ScalaNormalizer extends UntypedTreeMap:
        """ Simplifies Scala trees before they are translated: blocks consisting of
            just an expression are replaced by the expression, and empty blocks `{}`
            by `()`. A postfix match `e.match { cases }` becomes `e.matchWith({ cases })`.
            An instance creation `new A with B { body }` with several parents becomes a block
            that defines a local class `_anonymous_` with these parents and body, followed
            by `_anonymous_()`. A given class becomes a witness def that creates an
            anonymous class, see `givenWitness`.
        """
        override def transform(tree: Tree)(using Context): Tree =
            match tree:
            case Block(Nil, EmptyTree): Literal(Constant(()))(using tree.source).withSpan(tree.span)
            case Block(Nil, expr): transform(expr)
            case (tree: TypeDef) if tree.mods.`is`(Given):
                givenWitness(tree).map(transform).getOrElse(super.transform(tree))
            case New(impl: Template) as tree if impl.parents.length > 1:
                # `new A with B { body }` becomes a local class `_anonymous_` that is instantiated
                witness val given_SourceFile: util.SourceFile = tree.source
                name = "_anonymous_"
                cls = TypeDef(typeName(name), transform(impl)).withSpan(tree.span)
                Block(cls :: Nil, Apply(Ident(termName(name)), Nil)).withSpan(tree.span)
            case Match(selector, cases) as tree if isPostfixMatch(tree):
                src = tree.source
                fn = Select(selector, nme.matchWith)(using src).withSpan(tree.span.withEnd(tree.span.point))
                casesFn = Match(EmptyTree, cases)(using src).withSpan(tree.span)
                transform(Apply(fn, casesFn :: Nil)(using src).withSpan(tree.span))
            case (tree: WildcardFunction) if isInfixMatch(tree.body) or isPair(tree.body) or isAscribedCall(tree.body):
                # In `_.f match { cases }`, the placeholder function is the whole match. In Magic,
                # a placeholder in the selector of `match _.f:` would bind only to the selector,
                # so the function becomes a lambda with named parameters, `x => match x.f: cases`.
                # It must stay a match, not become `_.f.matchWith: cases`: Where a partial function
                # is expected, as in `xs.collect(_.f match { cases })`, a lambda whose body is a
                # match is a partial function that is defined where one of the cases matches,
                # but a lambda that calls `matchWith` is defined everywhere. A pair `_.f -> y`
                # becomes a lambda with named parameters as well, since it becomes `(_.f, y)`
                # in Magic, and so does an ascription `f(_): T`, where in Magic the placeholder
                # would bind only to `f(_)`.
                witness val given_SourceFile: util.SourceFile = tree.source
                params = tree.args.asInstanceOf[List[ValDef]]
                transform(withNamedParams(params, tree.body).withSpan(tree.span))
            case _: super.transform(tree)

        private def givenWitness(tree: TypeDef)(using Context): Option[DefDef] =
            """ A Scala given class

                    given c[Ts](using ...): B with { ... }

                as the witness def that creates an anonymous class

                    witness def c[Ts](using ...): B = new B:
                        ...

                Magic has no witness classes. What implicit search sees is the declared result
                type, so this works only as long as the parent accounts for the body. That rules
                out `AnyRef`, which declares none of the members the body defines, and parents
                that cannot be instantiated. The result is `None` for a given class that has to
                stay one, which `isTranslatableDef` then rejects.
            """
            match tree.rhs:
            case (impl: Template):
                match impl.parents:
                case parent :: Nil if not isAnyRefParent(parent) and isClassParent(parent):
                    witness val given_SourceFile: util.SourceFile = tree.source
                    templ = cpy.Template(impl)(constr = emptyConstructor, parents = parent :: Nil)
                    rhs = New(templ).withSpan(impl.span)
                    ddef = DefDef(tree.name.toTermName, impl.constr.paramss, parentType(parent), rhs)
                    Some(ddef.withMods(tree.mods).withSpan(tree.span).withAttachmentsFrom(tree))
                case _: `None`
            case _: `None`

        private def parentType(parent: Tree): Tree =
            """ The parent `parent` without its constructor arguments."""
            match parent:
            case Apply(fn, _): parentType(fn)
            case Annotated(arg, _): parentType(arg)
            case Select(New(tpt), nme.CONSTRUCTOR): tpt
            case _: parent

        private def isAnyRefParent(parent: Tree): Boolean =
            """ Is `parent` the parent `AnyRef`, which declares none of the members that the
                body of a given instance defines?
            """
            match parentType(parent):
            case Ident(name): name == tpnme.AnyRef or name == tpnme.Object
            case Select(_, name): name == tpnme.AnyRef or name == tpnme.Object
            case _: False

        private def isClassParent(parent: Tree): Boolean =
            """ Can `parent` be instantiated with `new`? An infix type such as `Int is Ord`
                cannot: it stands for a refinement, which is a legal parent of a given instance
                but not of an anonymous class.
            """
            match parentType(parent):
            case (_: Ident) | (_: Select) | (_: AppliedTypeTree): True
            case _: False

        private def isPair(tree: Tree)(using Context): Boolean =
            """ Is `tree` a pair `a -> b`?"""
            match tree:
            case InfixOp(_, op, _): op.name == nme.PUREARROW
            case _: False

        private def isAscribedCall(tree: Tree)(using Context): Boolean =
            """ Is `tree` an ascription `e: T` of an expression other than a placeholder?"""
            match tree:
            case Typed(e, _): not isSpread(tree) and not e.isInstanceOf[Ident]
            case _: False

        private def isInfixMatch(tree: Tree)(using Context): Boolean =
            """ Is `tree` a match `e match { cases }` with a selector, where `e` is not followed by a dot?"""
            match tree:
            case (tree: Match): not tree.selector.isEmpty and not tree.isInline and not isPostfixMatch(tree)
            case _: False

        private def withNamedParams(params: List[ValDef], body: Tree)(using Context): Function =
            """ The lambda `(x1, ..., xn) => body'`, where `body'` is `body` with references to the
                placeholder parameters `params` replaced by references to fresh names `xi`
            """
            used = collection.mutable.Set[Name]()

            collectNames =
                new UntypedTreeTraverser:
                    def traverse(tree: Tree)(using Context): Unit =
                        match tree:
                        case Ident(name): used += name.toTermName
                        case (tree: MemberDef): used += tree.name.toTermName
                        case _: ()
                        traverseChildren(tree)

            collectNames.traverse(body)
            fresh = Iterator.`from`(0).map(i => termName(if i == 0: "x" else: s"x{i}")).filterNot(used.contains)
            renaming = params.map(x => (x.name, fresh.next())).toMap

            rename =
                new UntypedTreeMap:
                    override def transform(tree: Tree)(using Context): Tree =
                        match tree:
                        case Ident(name: TermName) if renaming.contains(name): cpy.Ident(tree)(renaming(name))
                        case _: super.transform(tree)

            Function(params.map(p => cpy.ValDef(p)(name = renaming(p.name))), rename.transform(body))

        private def isPostfixMatch(tree: Match)(using Context): Boolean =  # not so for sub-cases
            """ Is `tree` a match `e.match { cases }`, where the selector is followed by a dot?"""
            not tree.selector.isEmpty and tree.selector.span.exists and tree.span.exists and tree.selector.span.end <= tree.span.point
            and tree.source.textContent.substring(tree.selector.span.end, tree.span.point).nn.trim == "."

    def isMagic(tree: Trees.Tree[?])(using Context): Boolean =
        """ Should `tree` be printed in Magic syntax?"""
        not tree.hasType and tree.source.ext.isMagic

    private val MaxLineWidth = 100
    """ The maximal length of a line, not counting indentation"""

    private val keywordOps = Set("and", "or", "not", "in", "is")
    """ Keywords that are represented as operator names in trees"""

    # Magic precedences of operands translated from Scala, where higher binds tighter.
    # Infix operators other than the ones below have precedences between 1 and 10.
    private val LowestPrec = -10  # lambdas, conditionals, assignments, ...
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
