# package dotty.tools
# package dotc
# package parsing
from .core.Names import *
from .core.Contexts import *
from .core.Decorators import *
from .util.Spans import *
from .core.StdNames import *
from .core.Comments import *
from .util import SourceFile
from .util.Chars import *
from .util import SourcePosition
from .util.Spans import Span
from .config import Config
from .Tokens import *
from scala.annotation import switch, tailrec
from scala.collection import mutable
from scala.collection.immutable import SortedMap
from .rewrites.Rewrites import patch
from .config import Feature
from .config.Feature import migrateTo3, sourceVersion
from .config.SourceVersion import `3.0`, `3.0-migration`
from .config import MigrationVersion
from .reporting import *
from .reporting.messages import IndentationWarning
from .cc import SafeRefs
from java.util import Objects
from .dotty.tools.dotc.reporting.Message import rewriteNotice
from .dotty.tools.dotc.config.Feature import sourceVersion

object Scanners:
    type Offset = Int
    """ Offset into source character array"""

    val NoOffset: Offset = -1
    """ An undefined offset"""

    type Token = Int
    private val identity: IndentWidth => IndentWidth = Predef.identity

    trait TokenData:
        var token: Token := EMPTY
        """ the next token"""

        var offset: Offset := 0
        """ the offset of the first character of the current token"""

        var lastOffset: Offset := 0
        """ the offset of the character following the token preceding this one"""

        var lineOffset: Offset := -1
        """ the offset of the newline immediately preceding the token, or -1 if
            token is not preceded by a newline.
        """

        var name: SimpleName | Null := None
        """ the name of an identifier"""

        var strVal: String | Null := None
        """ the string value of a literal"""

        var base: Int := 0
        """ the base of a number"""

        var delimChar: Char := 0
        """ the delimiter character of a string, relevant only for STRINGLIT tokens"""

        var delimCount := 0
        """ the number of leading delimiters of a string, relevant only for STRINGLIT tokens"""

        open def copyFrom(td: TokenData): Unit =
            self.token := td.token
            self.offset := td.offset
            self.lastOffset := td.lastOffset
            self.lineOffset := td.lineOffset
            self.name := td.name
            self.strVal := td.strVal
            self.base := td.base
            self.delimChar := td.delimChar
            self.delimCount := td.delimCount

        open def isNewLine = token == NEWLINE or token == NEWLINES
        open def isStatSep = isNewLine or token == SEMI
        open def isIdent = token == IDENTIFIER or token == BACKQUOTED_IDENT

        open def isIdent(name: Name) =
            token == IDENTIFIER and (self.name: Name | Null) == (name: Name | Null)

        open def isNestedStart = token == LBRACE or token == INDENT
        open def isNestedEnd = token == RBRACE or token == OUTDENT
        open def isColon = token == COLONop or token == COLONfollow or token == COLONeol

        open def isAfterLineEnd: Boolean = lineOffset >= 0
        """ Is current token first one after a newline?"""

        open def isOperator =
            token == BACKQUOTED_IDENT or token == IDENTIFIER and isOperatorPart(name.nn(name.nn.length - 1))

        open def isArrow = token == ARROW or token == CTXARROW

    abstract class ScannerCommon(source: SourceFile, limit: Offset = -1)(using Context) extends StringReader, TokenData:
        open val buf: String = source.textContent()
        open val endIdx = if limit >= 0 and limit < buf.length: limit else: buf.length
        def nextToken(): Unit

        # Errors -----------------------------------------------------------------

        var errOffset: Offset := NoOffset
        """ the last error offset"""

        #[protected]# open def error(msg: String, off: Offset): Unit =
            """ Implements CharArrayReader's error method"""
            error(msg.toMessage, off)

        open def error(msg: Message, off: Offset = offset): Unit =
            """ Generate an error at the given offset"""
            errorButContinue(msg, off)
            token := ERROR
            errOffset := off

        open def errorButContinue(msg: Message, off: Offset = offset): Unit =
            report.error(msg, sourcePos(off))

        open def incompleteInputError(msg: Message): Unit =
            """ signal an error where the input ended in the middle of a token"""
            report.incompleteInputError(msg, sourcePos())
            token := EOF
            errOffset := offset

        open def sourcePos(off: Offset = offset): SourcePosition = source.atSpan(Span(off))
        # Setting token data ----------------------------------------------------

        #[protected]# open def initialCharBufferSize = 1024

        #[protected]# open val litBuf = java.lang.StringBuilder(initialCharBufferSize)
        """ A character buffer for literals"""

        #[protected]# open def putChar(c: Char): Unit = litBuf.append(c)
        """ append Unicode character to "litBuf" buffer"""

        inline def finishNamed(): Unit = finishNamedToken(IDENTIFIER, self)
        """ Finish an IDENTIFIER with `this.name`."""

        open def finishNamedToken(idtoken: Token, target: TokenData): Unit =
            """ Clear buffer and set name and token.
                If `target` is different from `this`, don't treat identifiers as end tokens.
            """
            name = termName(litBuf.toString)
            target.name := name
            litBuf.setLength(0)
            if name.contains(c'$') and Feature.safeEnabled and not SafeRefs.allowDollarIn(name):
                report.error(em"Identifier may not contain '$' in safe mode", sourcePos())
            target.token := idtoken
            if idtoken == IDENTIFIER:
                converted = toToken(target.name.nn)
                if converted != END or (target `eq` self): target.token := converted

        def toToken(name: SimpleName): Token
        """ The token for given `name`. Either IDENTIFIER or a keyword."""

        open def setStrVal(): Unit =
            """ Clear buffer and set string"""
            strVal := litBuf.toString
            litBuf.setLength(0)

        inline def isNumberSeparator(c: Char): Boolean = c == c'_'
        open def removeNumberSeparators(s: String): String = s.replace("_", "")

        # disallow trailing numeric separator char, but continue lexing
        open def checkNoTrailingSeparator(): Unit =
            if (not litBuf.isEmpty and isNumberSeparator(litBuf.charAt(litBuf.length - 1))):
                errorButContinue(em"trailing separator is not allowed", offset + litBuf.length - 1)

    open class Scanner(source: SourceFile, override open val startFrom: Offset = 0, limit: Offset = -1, profile: Profile = Profile.`None`, allowIndent: Boolean = True)(using Context) extends ScannerCommon(source, limit):
        open val keepComments = not ctx.settings.XdropComments.value

        private[Scanners] var allowLeadingInfixOperators := True
        """ A switch whether operators at the start of lines can be infix operators"""

        var debugTokenStream := False
        open val showLookAheadOnDebug = False
        open val rewrite = ctx.settings.rewrite.value
        open val oldSyntax = ctx.settings.oldSyntax.value
        open val newSyntax = ctx.settings.newSyntax.value or sourceVersion.requiresNewSyntax
        open val rewriteToIndent = ctx.settings.indent.value and rewrite
        open val rewriteNoIndent = ctx.settings.noindent.value and rewrite

        open val noindentSyntax =
            ctx.settings.noindent.value or ctx.settings.oldSyntax.value
            or (migrateTo3 and not ctx.settings.indent.value)

        open val indentSyntax =
            ((if (Config.defaultIndent): not noindentSyntax else: ctx.settings.indent.value) or rewriteNoIndent)
            and allowIndent

        if (rewrite):
            s = ctx.settings
            rewriteTargets = List(s.newSyntax, s.oldSyntax, s.indent, s.noindent)
            enabled = rewriteTargets.filter(_.value)
            if (enabled.length > 1):
                error(em"illegal combination of -rewrite targets: {enabled(0).name} and {enabled(1).name}")
        private var myLanguageImportContext: Context := ctx
        open def languageImportContext = myLanguageImportContext
        def languageImportContext_=(c: Context) = myLanguageImportContext := c
        open def featureEnabled(name: TermName) = Feature.enabled(name)(using languageImportContext)
        open def erasedEnabled = featureEnabled(Feature.erasedDefinitions)
        open def trackedEnabled = featureEnabled(Feature.modularity)

        open def dedentedStringLiteralsEnabled =
            featureEnabled(Feature.dedentedStringLiterals) or Feature.magicEnabled

        private var postfixOpsEnabledCache := False
        private var postfixOpsEnabledCtx: Context := NoContext

        open def postfixOpsEnabled =
            if postfixOpsEnabledCtx `ne` myLanguageImportContext:
                postfixOpsEnabledCache := featureEnabled(nme.postfixOps)
                postfixOpsEnabledCtx := myLanguageImportContext
            postfixOpsEnabledCache

        private var docstringMap: SortedMap[Int, Comment] := SortedMap.empty
        """ All doc comments kept by their end position in a `Map`.

           Note: the map is necessary since the comments are looked up after an
           entire definition is parsed, and a definition can contain nested
           definitions with their own docstrings.
        """

        #[ A Buffer for comments ]#
        private val commentBuf = new mutable.ListBuffer[Comment]

        open def comments: List[Comment] = commentBuf.toList
        """ Return a list of all the comments"""

        private def addComment(comment: Comment): Unit =
            lookahead = lookaheadReader()

            def nextPos: Int =
                match (lookahead.getc(): @switch):
                case c' ' | c'\t' | CR | LF | FF: nextPos
                case _: lookahead.charOffset - 1

            docstringMap := docstringMap + ((nextPos, comment))

        open def getDocComment(pos: Int): Option[Comment] = docstringMap.get(pos)
        """ Returns the closest docstring preceding the position supplied"""

        private val currentCommentBuf = java.lang.StringBuilder(initialCharBufferSize)
        """ A buffer for comments"""

        open def toToken(identifier: SimpleName): Token =
            def handleMigration(keyword: Token): Token =
                if scala3keywords.contains(keyword) and migrateTo3:
                    what = tokenString(keyword)
                    report.errorOrMigrationWarning(
                        em"{what} is now a keyword, write `{what}` instead of {what} to keep it as an identifier{rewriteNotice("This", `3.0-migration`)}",
                        sourcePos(),
                        MigrationVersion.Scala2to3
                    )
                    if MigrationVersion.Scala2to3.needsPatch:
                        patch(source, Span(offset), "`")
                        patch(source, Span(offset + identifier.length), "`")
                    IDENTIFIER
                else: keyword

            kwMap.get(identifier).map(handleMigration).getOrElse(IDENTIFIER)

        open def newTokenData: TokenData =
            new TokenData:
                pass

        open val next = newTokenData
        """ We need one token lookahead and one token history"""

        private val prev = newTokenData

        var currentRegion: Region := Indented(IndentWidth.Zero, EMPTY, None)
        """ The current region. This is initially an Indented region with zero indentation width."""

        # Error recovery ------------------------------------------------------------

        private def lastKnownIndentWidth: IndentWidth =
            def recur(r: Region): IndentWidth =
                knownWidth = r.knownWidth
                if knownWidth == None: recur(r.enclosing) else: knownWidth

            recur(currentRegion)

        private var skipping := False

        open def skip(): Unit =
            """ Skip on error to next safe point."""
            lastRegion = currentRegion
            skipping := True

            def atStop =
                token == EOF
                or (currentRegion `eq` lastRegion) and (isStatSep or closingParens.contains(token) and lastRegion.toList.exists(_.closedBy == token) or token == COMMA and lastRegion.toList.exists(_.commasExpected) or token == OUTDENT and indentWidth(offset) < lastKnownIndentWidth)

            # stop at OUTDENT if the new indentwidth is smaller than the indent width of
            # currentRegion. This corrects for the problem that sometimes we don't see an INDENT
            # when skipping and therefore might erroneously end up syncing on a nested OUTDENT.
            if debugTokenStream: println(s"\nSTART SKIP AT {sourcePos().line + 1}, {self} in {currentRegion}")
            var noProgress := 0
            # Defensive measure to ensure we always get out of the following while loop
            # even if source file is weirdly formatted (i.e. we never reach EOF)
            var prevOffset := offset
            while not atStop and noProgress < 3:
                nextToken()
                if offset <= prevOffset: noProgress += 1
                else:
                    prevOffset := offset
                    noProgress := 0
            if debugTokenStream: println(s"\nSTOP SKIP AT {sourcePos().line + 1}, {self} in {currentRegion}")
            if token == OUTDENT: dropUntil(_.isInstanceOf[Indented])
            skipping := False

        # Get next token ------------------------------------------------------------

        private def inMultiLineInterpolation =
            """ Are we directly in a multiline string interpolation expression?
                @pre inStringInterpolation
            """
            match currentRegion:
            case InString(_, delimCount, _): delimCount >= 3
            case _: False

        open def skipToken(): Offset =
            """ read next token and return last offset"""
            off = offset
            nextToken()
            off

        open def skipToken[T](result: T): T =
            nextToken()
            result

        private inline def dropUntil(inline matches: Region => Boolean): Unit =
            while not matches(currentRegion) and not currentRegion.isOutermost:
                currentRegion := currentRegion.enclosing

        open def adjustSepRegions(lastToken: Token): Unit =
            match (lastToken: @switch):
            case LPAREN | LBRACKET: currentRegion := InParens(lastToken, currentRegion)
            case LBRACE: currentRegion := InBraces(currentRegion)
            case RBRACE:
                dropUntil(_.isInstanceOf[InBraces])
                if not currentRegion.isOutermost: currentRegion := currentRegion.enclosing
            case RPAREN | RBRACKET:
                match currentRegion:
                case InParens(prefix, outer) if prefix + 1 == lastToken: currentRegion := outer
                case _: ()
            case OUTDENT:
                match currentRegion:
                case (r: Indented) if not r.isOutermost: currentRegion := r.enclosing
                case _: ()
            case STRINGLIT:
                match currentRegion:
                case InString(_, _, outer): currentRegion := outer
                case _: ()
            case _: ()

        private def getNextToken(lastToken: Token): Unit =
            """ Read a token or copy it from `next` tokenData"""
            if next.token == EMPTY:
                lastOffset := lastCharOffset
                match currentRegion:
                case (r: InString) if lastToken != STRINGPART: fetchStringPart(r)
                case _: fetchToken()
                if token == ERROR: adjustSepRegions(STRINGLIT)  # make sure we exit enclosing string literal
            else:
                self.copyFrom(next)
                next.token := EMPTY

        open def nextToken(): Unit =
            """ Produce next token, filling TokenData fields of Scanner."""
            lastToken = token
            lastName = name
            adjustSepRegions(lastToken)
            getNextToken(lastToken)
            if isAfterLineEnd: handleNewLine(lastToken)
            postProcessToken(lastToken, lastName)
            profile.recordNewToken()
            printState()

        def printState() =
            if debugTokenStream and (showLookAheadOnDebug or not isInstanceOf[LookaheadScanner]):
                print(s"[{show}{if isInstanceOf[LookaheadScanner]: "(LA)" else: ""}]")

        open def insert(token: Token, offset: Int) =
            """ Insert `token` at assumed `offset` in front of current one."""
            assert(next.token == EMPTY, next)
            next.copyFrom(self)
            self.offset := offset
            self.token := token

        open def isLeadingInfixOperator(nextWidth: IndentWidth = indentWidth(offset), inConditional: Boolean = True) =
            """ A leading symbolic or backquoted identifier is treated as an infix operator if
                 - it does not follow a blank line, and
                 - it is followed by at least one whitespace character and a
                   token that can start an expression.
                 - if the operator appears on its own line, the next line must have at least
                   the same indentation width as the operator. See pos/i12395 for a test where this matters.
                If a leading infix operator is found and the source version is `3.0-migration`, emit a change warning.
            """
            allowLeadingInfixOperators and isOperator and (isWhitespace(ch) or ch == LF or Feature.ccEnabled and (isIdent(nme.PUREARROW) or isIdent(nme.PURECTXARROW)) and ch == c'{{') and not pastBlankLine and:
                # Is current lexeme  assumed to start an expression?
                # This is the case if the lexime is one of the tokens that
                # starts an expression or it is a COLONeol. Furthermore, if
                # the previous token is in backticks, the lexeme may not be a binary operator.
                # I.e. in
                #
                #   a
                #   `x` += 1
                #
                # `+=` is not assumed to start an expression since it follows an identifier
                # in backticks and is a binary operator. Hence, `x` is not classified as a
                # leading infix operator.
                def assumeStartsExpr(lexeme: TokenData) =
                    (canStartExprTokens.contains(lexeme.token) or lexeme.token == COLONeol)
                    and (not lexeme.isOperator or nme.raw.isUnary(lexeme.name))

                lookahead = LookaheadScanner()
                lookahead.allowLeadingInfixOperators := False
                # force a NEWLINE a after current token if it is on its own line
                lookahead.nextToken()
                assumeStartsExpr(lookahead)
                or lookahead.token == NEWLINE and assumeStartsExpr(lookahead.next) and indentWidth(offset) <= indentWidth(lookahead.next.offset)
            and:
                match currentRegion:
                case (r: Indented):
                    r.width <= nextWidth or:
                        match r.outer:
                        case None: True
                        case Indented(outerWidth, _, _) as ro:
                            outerWidth < nextWidth and not ro.otherIndentWidths.contains(nextWidth)
                        case outer: outer.indentWidth < nextWidth
                case _: True
            and:
                if migrateTo3:
                    val (what, previous) =
                        if inConditional: ("Rest of line", "previous expression in parentheses")
                        else: ("Line", "expression on the previous line")
                    report.errorOrMigrationWarning(
                        em"{what} starts with an operator;\n                |it is now treated as a continuation of the {previous},\n                |not as a separate statement.",
                        sourcePos(),
                        MigrationVersion.Scala2to3
                    )
                True

        open def indentWidth(offset: Offset, buf: String = self.buf): IndentWidth =
            """ The indentation width of the given offset."""
            from .IndentWidth import Run, Conc

            def recur(idx: Int, ch: Char, n: Int, k: IndentWidth => IndentWidth): IndentWidth =
                if (idx < 0): k(Run(ch, n))
                else:
                    nextChar = buf.charAt(idx)
                    if (nextChar == LF): k(Run(ch, n))
                    else if (nextChar == c' ' or nextChar == c'\t'):
                        if (nextChar == ch): recur(idx - 1, ch, n + 1, k)
                        else:
                            val k1: IndentWidth => IndentWidth = if (n == 0): k else: Conc(_, Run(ch, n))
                            recur(idx - 1, nextChar, 1, k1)
                    else: recur(idx - 1, c' ', 0, identity)

            recur(offset - 1, c' ', 0, identity)
        end indentWidth

        open def handleNewLine(lastToken: Token) =
            """ Handle newlines, possibly inserting an INDENT, OUTDENT, NEWLINE, or NEWLINES token
                in front of the current token. This depends on whether indentation is significant or not.

                Indentation is _significant_ if indentSyntax is set, and we are not inside a
                {...}, [...], (...), case ... => pair, nor in a if/while condition
                (i.e. currentRegion is empty).

                There are three rules:

                 1. Insert NEWLINE or NEWLINES if

                    - the closest enclosing sepRegion is { ... } or for ... do/yield,
                       or we are on the toplevel, i.e. currentRegion is empty, and
                    - the previous token can end a statement, and
                    - the current token can start a statement, and
                    - the current token is not a leading infix operator, and
                    - if indentation is significant then the current token starts at the current
                      indentation width or to the right of it.

                    The inserted token is NEWLINES if the current token is preceded by a
                    whitespace line, or NEWLINE otherwise.

                 2. Insert INDENT if

                    - indentation is significant, and
                    - the last token can start an indentation region.
                    - the indentation of the current token is strictly greater than the previous
                      indentation width, or the two widths are the same and the current token is
                      one of `:` or `match`.

                    The following tokens can start an indentation region:

                       :  =  =>  <-  if  then  else  while  do  try  catch
                       finally  for  yield  match  throw  return  with

                    Inserting an INDENT starts a new indentation region with the indentation of the current
                    token as indentation width.

                 3. Insert OUTDENT if

                    - indentation is significant, and
                    - the indentation of the current token is strictly less than the
                      previous indentation width,
                    - the current token is not a leading infix operator.

                    Inserting an OUTDENT closes an indentation region. In this case, issue an error if
                    the indentation of the current token does not match the indentation of some previous
                    line in an enclosing indentation region.

                    If a token is inserted and consumed, the original source token is still considered to
                    start a new line, so the process that inserts an OUTDENT might repeat several times.

                Indentation widths are strings consisting of spaces and tabs, ordered by the prefix relation.
                I.e. `a <= b` iff `b.startsWith(a)`. If indentation is significant it is considered an error
                if the current indentation width and the indentation of the current token are incomparable.
            """
            var indentIsSignificant := False
            var newlineIsSeparating := False
            var lastWidth := IndentWidth.Zero
            var indentPrefix := EMPTY
            nextWidth = indentWidth(offset)

            # If nextWidth is an indentation level not yet seen by enclosing indentation
            # region, invoke `handler`.
            inline def handleNewIndentWidth(r: Region, inline handler: Indented => Unit): Unit =
                match r:
                case Indented(curWidth, prefix, outer) as r if curWidth < nextWidth and not r.otherIndentWidths.contains(nextWidth) and nextWidth != lastWidth:
                    handler(r)
                case _: ()

            inline def isContinuing =
                """ Is this line seen as a continuation of last line? We assume that
                     - last line ended in a token that can end a statement
                     - current line starts with a token that can start a statement
                     - current line does not start with a leading infix operator
                    The answer is different for Scala-2 and Scala-3.
                     - In Scala 2: Only `{` is treated as continuing, irrespective of indentation.
                       But this is in fact handled by Parser.argumentStart which skips a NEWLINE,
                       so we always assume false here.
                     - In Scala 3: Only indented statements are treated as continuing, as long as
                       they start with `(`, `[` or `{`, or the last statement ends in a `return`.
                     The Scala 2 rules apply under source `3.0-migration` or under `-no-indent`.
                """
                lastWidth < nextWidth and (openParensTokens.contains(token) or lastToken == RETURN) and not pastBlankLine and not migrateTo3
                and not noindentSyntax

            match currentRegion:
            case (r: Indented):
                indentIsSignificant := indentSyntax
                lastWidth := r.width
                newlineIsSeparating := lastWidth <= nextWidth or r.isOutermost
                indentPrefix := r.prefix
            case (_: InString) | (_: SingleLineLambda): ()
            case r:
                indentIsSignificant := indentSyntax
                r.proposeKnownWidth(nextWidth, lastToken)
                lastWidth := r.indentWidth
                newlineIsSeparating := r.isInstanceOf[InBraces]

            # can emit OUTDENT if line is not non-empty blank line at EOF
            inline def isTrailingBlankLine: Boolean =
                token == EOF and:
                    end = endIdx - 1  # take terminal NL as empty last line
                    prev = buf.lastIndexWhere(not isWhitespace(_), end = end)
                    prev < 0 or end - prev > 0 and isLineBreakChar(buf.charAt(prev))

            inline def canDedent: Boolean =
                lastToken != INDENT and not isLeadingInfixOperator(nextWidth) and not statCtdTokens.contains(lastToken)
                and not isTrailingBlankLine

            if currentRegion.closedBy == ENDlambda: insert(ENDlambda, lineOffset)
            else if newlineIsSeparating and canEndStatTokens.contains(lastToken) and canStartStatTokens.contains(token) and not isLeadingInfixOperator(nextWidth) and not isContinuing:
                insert(if (pastBlankLine): NEWLINES else: NEWLINE, lineOffset)
            else if indentIsSignificant:
                if nextWidth < lastWidth or nextWidth == lastWidth and (indentPrefix == MATCH or indentPrefix == CATCH) and token != CASE:
                    if currentRegion.isOutermost:
                        if nextWidth < lastWidth: currentRegion := topLevelRegion(nextWidth)
                    else if canDedent:
                        match currentRegion:
                        case (r: Indented):
                            insert(OUTDENT, offset)
                            handleNewIndentWidth(r.enclosing, ir =>
                                if next.token == DOT and not nextWidth.isClose(r.indentWidth) and not nextWidth.isClose(ir.indentWidth):
                                    ir.otherIndentWidths += nextWidth
                                else:
                                    lw = lastWidth
                                    errorButContinue:
                                        em"The start of this line does not match any of the previous indentation widths.\n                          |Indentation width of current line : {nextWidth}\n                          |This falls between previous widths: {ir.width} and {lw}"
                            )
                        case r:
                            if skipping:
                                if r.enclosing.isClosedByUndentAt(nextWidth): insert(OUTDENT, offset)
                            else if r.isInstanceOf[InBraces] and not closingRegionTokens.contains(token):
                                report.warning(IndentationWarning(isLeft = True, missing = RBRACE), sourcePos())
                else if lastWidth < nextWidth or lastWidth == nextWidth and (lastToken == MATCH or lastToken == CATCH) and token == CASE:
                    if canStartIndentTokens.contains(lastToken):
                        currentRegion := Indented(nextWidth, lastToken, currentRegion)
                        insert(INDENT, offset)
                    else if lastToken == SELFARROW: currentRegion.knownWidth := nextWidth
                else if (lastWidth != nextWidth):
                    lw = lastWidth
                    errorButContinue(spaceTabMismatchMsg(lw, nextWidth))
            if token != OUTDENT: handleNewIndentWidth(currentRegion, _.otherIndentWidths += nextWidth)
            if next.token == EMPTY: profile.recordNewLine()
        end handleNewLine

        open def spaceTabMismatchMsg(lastWidth: IndentWidth, nextWidth: IndentWidth): Message =
            em"Incompatible combinations of tabs and spaces in indentation prefixes.\n          |Previous indent : {lastWidth}\n          |Latest indent   : {nextWidth}"

        open def observeColonEOL(inTemplate: Boolean): Unit =
            enabled =
                if token == COLONop and inTemplate:
                    report.deprecationWarning(
                        em"`:` after symbolic operator is deprecated; use backticks around operator instead",
                        sourcePos(offset)
                    )
                    True
                else: token == COLONfollow and (inTemplate or sourceVersion.enablesFewerBraces)

            if enabled:
                peekAhead()
                atEOL = isAfterLineEnd or token == EOF
                reset()
                if atEOL: token := COLONeol

        # consume => and insert <indent> if applicable. Used to detect colon arrow: x =>
        open def observeArrowIndented(): Unit =
            if isArrow and indentSyntax:
                peekAhead()
                atEOL = isAfterLineEnd
                atEOF = token == EOF
                reset()
                if atEOF: token := EOF
                else if atEOL:
                    nextWidth = indentWidth(next.offset)
                    lastWidth = currentRegion.indentWidth
                    if lastWidth < nextWidth:
                        currentRegion := Indented(nextWidth, COLONeol, currentRegion)
                        offset := next.offset
                        token := INDENT

        open def observeIndented(): Unit =
            if indentSyntax and isNewLine:
                nextWidth = indentWidth(next.offset)
                lastWidth = currentRegion.indentWidth
                if lastWidth < nextWidth:
                    currentRegion := Indented(nextWidth, COLONeol, currentRegion)
                    offset := next.offset
                    token := INDENT

        open def observeOutdented(): Unit =
            """ Insert an <outdent> token if next token closes an indentation region.
                or next token is a comma and we expect a comma in an outer region.
                Exception: don't insert <outdent> in front of case.
            """
            match currentRegion:
            case (r: Indented) if not r.isOutermost and (acceptOutdentTokens.contains(token) or token == COMMA and r.outer.nn.commasExpectedInEnclosing) and next.token == EMPTY:  # nn ok, we are not the outermost region
                insert(OUTDENT, offset)
            case _: ()

        open def peekAhead() =
            prev.copyFrom(self)
            getNextToken(token)
            if token == END and not isEndMarker: token := IDENTIFIER

        open def reset() =
            next.copyFrom(self)
            self.copyFrom(prev)

        open def closeIndented() =
            match currentRegion:
            case (r: Indented) if not r.isOutermost: insert(OUTDENT, offset)
            case _: ()

        open def postProcessToken(lastToken: Token, lastName: SimpleName | Null): Unit =
            """ - Join CASE + CLASS => CASECLASS, CASE + OBJECT => CASEOBJECT
                       SEMI + ELSE => ELSE, COLON following id/)/] => COLONfollow
                - Insert missing OUTDENTs at EOF
            """
            def fuse(tok: Int) =
                token := tok
                offset := prev.offset
                lastOffset := prev.lastOffset
                lineOffset := prev.lineOffset

            match (token: @switch):
            case CASE:
                peekAhead()
                if (token == CLASS): fuse(CASECLASS)
                else if (token == OBJECT): fuse(CASEOBJECT)
                else: reset()
            case SEMI:
                peekAhead()
                if (token != ELSE): reset()
            case COMMA:
                if closingParens.contains(currentRegion.closedBy) and currentRegion.commasExpected:
                    peekAhead()
                    if isAfterLineEnd and closingParens.contains(token):
                        # encountered a trailing comma
                        # reset only the lastOffset
                        # so that the tree's span is correct
                        lastOffset := prev.lastOffset
                    else: reset()
            case ARROW:
                match currentRegion:
                case (r: Indented) if r.outer.isInstanceOf[InCase]: insert(OUTDENT, offset)
                case _: ()
            case END: if not isEndMarker: token := IDENTIFIER
            case COLONop:
                if lastToken == IDENTIFIER and lastName != None and isIdentifierStart(lastName.head) or colonEOLPredecessors.contains(lastToken):
                    token := COLONfollow
            case RBRACE | RPAREN | RBRACKET: closeIndented()
            case EOF: if not source.maybeIncomplete: closeIndented()
            case _: ()

        #[protected]# open def isEndMarker: Boolean =
            if indentSyntax and isAfterLineEnd:
                endLine = source.offsetToLine(offset)

                lookahead =
                    new LookaheadScanner():
                        override def isEndMarker = False

                lookahead.nextToken()
                if endMarkerTokens.contains(lookahead.token) and source.offsetToLine(lookahead.offset) == endLine:
                    lookahead.nextToken()
                    if lookahead.token == EOF or source.offsetToLine(lookahead.offset) > endLine: return True
            False

        private def pastBlankLine: Boolean =
            """ Is there a blank line between the current token and the last one?
                A blank line consists only of characters <= ' '.
                @pre  afterLineEnd().
            """
            end = offset

            def recur(idx: Offset, isBlank: Boolean): Boolean =
                idx < end and:
                    ch = buf.charAt(idx)
                    if (ch == LF or ch == FF): isBlank or recur(idx + 1, True)
                    else: recur(idx + 1, isBlank and ch <= c' ')

            recur(lastOffset, False)

        from .Character import isHighSurrogate, isLowSurrogate, isUnicodeIdentifierPart, isUnicodeIdentifierStart, isValidCodePoint, toCodePoint

        # f"\\u$c%04x" or f"${"\\"}u$c%04x"
        private def toUnicode(c: Char): String =
            s = c.toInt.toHexString
            "\\u" + "0" * (4 - s.length) + s

        # given char (ch) is high surrogate followed by low, codepoint passes predicate.
        # true means supplementary chars were put to buffer.
        # strict to require low surrogate (if not in string literal).
        private def isSupplementary(high: Char, test: Int => Boolean, strict: Boolean = True): Boolean =
            isHighSurrogate(high) and:
                var res := False
                low = lookaheadChar()
                if isLowSurrogate(low):
                    codepoint = toCodePoint(high, low)
                    if isValidCodePoint(codepoint):
                        if test(codepoint):
                            putChar(high)
                            putChar(low)
                            nextChar()
                            nextChar()
                            res := True
                    else: error(em"illegal character '{toUnicode(high)}{toUnicode(low)}'")
                else if not strict:
                    putChar(high)
                    nextChar()
                    res := True
                else: error(em"illegal character '{toUnicode(high)}' missing low surrogate")
                res

        private def atSupplementary(ch: Char, f: Int => Boolean): Boolean =
            isHighSurrogate(ch) and:
                hi = ch
                lo = lookaheadChar()
                isLowSurrogate(lo) and:
                    codepoint = toCodePoint(hi, lo)
                    isValidCodePoint(codepoint) and f(codepoint)

        inline def recognizeInterpolationId() =
            if (ch == c'"' or ch == c"'") and token == IDENTIFIER: token := INTERPOLATIONID

        #[protected]# def fetchToken(): Unit =
            """ read next token, filling TokenData fields of Scanner."""
            offset := charOffset - 1
            lineOffset := if (lastOffset < lineStartOffset): lineStartOffset else: -1
            name := None
            match (ch: @switch):
            case c' ' | c'\t' | CR | LF | FF:
                nextChar()
                fetchToken()
            case c'A' | c'B' | c'C' | c'D' | c'E' | c'F' | c'G' | c'H' | c'I' | c'J' | c'K' | c'L' | c'M' | c'N' | c'O' | c'P' | c'Q' | c'R' | c'S' | c'T' | c'U' | c'V' | c'W' | c'X' | c'Y' | c'Z' | c'$' | c'_' | c'a' | c'b' | c'c' | c'd' | c'e' | c'f' | c'g' | c'h' | c'i' | c'j' | c'k' | c'l' | c'm' | c'n' | c'o' | c'p' | c'q' | c'r' | c's' | c't' | c'u' | c'v' | c'w' | c'x' | c'y' | c'z':
                putChar(ch)
                nextChar()
                getIdentRest()
                recognizeInterpolationId()
            case c'<':  # is XMLSTART?
                def fetchLT() =
                    last = if (charOffset >= 2): buf.charAt(charOffset - 2) else: c' '
                    nextChar()
                    match last:
                    case c' ' | c'\t' | c'\n' | c'{{' | c'(' | c'>' if xml.Utility.isNameStart(ch) or ch == c'!' or ch == c'?':
                        token := XMLSTART
                    case _:
                        # Console.println("found '<', but last is '" + in.last +"'"); // DEBUG
                        putChar(c'<')
                        getOperatorRest()

                fetchLT()
            case c'~' | c'!' | c'@' | c'#' | c'%' | c'^' | c'*' | c'+' | c'-' | #['<' | ]# c'>' | c'?' | c':' | c'=' | c'&' | c'|' | c'\\':
                putChar(ch)
                nextChar()
                getOperatorRest()
            case c'/':
                if (skipComment()): fetchToken()
                else:
                    putChar(c'/')
                    getOperatorRest()
            case c'0' | c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9': getNumber()
            case c'`': getBackquotedIdent()
            case c'"':
                delimChar := c'"'
                delimCount := 1
                fetchString()
            case c"'":
                def fetchCharLit(): Unit =
                    nextChar()
                    if isIdentifierStart(ch):
                        charLitOr:
                            getIdentRest()
                            QUOTEID
                    else if isOperatorPart(ch) and ch != c'\\':
                        charLitOr:
                            getOperatorRest()
                            QUOTEID
                    else:
                        match ch:
                        case c'{{' | c'[' | c' ' | c'\t' if lookaheadChar() != c"'": token := QUOTE
                        case _ if not isAtEnd and ch != SU and ch != CR and ch != LF:
                            isEmptyCharLit = (ch == c"'")
                            getLitChar()
                            if ch == c"'":
                                if isEmptyCharLit: error(em"empty character literal (use '\\'' for single quote)")
                                else if litBuf.length != 1:
                                    error:
                                        em"illegal codepoint in Char constant: {litBuf.toString.map(toUnicode).mkString("'", "", "'")}"
                                else: finishCharLit()
                            else if isEmptyCharLit: error(em"empty character literal")
                            else: error(em"unclosed character literal")
                        case _: error(em"unclosed character literal")

                if lookaheadChar() == c"'" and dedentedStringLiteralsEnabled:
                    delimChar := c"'"
                    delimCount := 1
                    fetchString()
                else: fetchCharLit()
            case c'.':
                nextChar()
                if (c'0' <= ch and ch <= c'9'):
                    putChar(c'.')
                    getFraction()
                    setStrVal()
                else: token := DOT
            case c';':
                nextChar()
                token := SEMI
            case c',':
                nextChar()
                token := COMMA
            case c'(':
                nextChar()
                token := LPAREN
            case c'{{':
                nextChar()
                token := LBRACE
            case c')':
                nextChar()
                token := RPAREN
            case c'}}':
                match currentRegion:
                case InBraces(InString(c'"', count, _)) if count >= 3: nextRawChar()
                case _: nextChar()
                token := RBRACE
            case c'[':
                nextChar()
                token := LBRACKET
            case c']':
                nextChar()
                token := RBRACKET
            case SU:
                if (isAtEnd): token := EOF
                else:
                    error(em"illegal character")
                    nextChar()
            case _:
                def fetchOther() =
                    if ch == c'⇒':
                        nextChar(); token := ARROW
                        report.deprecationWarning(
                            em"The unicode arrow `⇒` is deprecated, use `=>` instead. If you still wish to display it as one character, consider using a font with programming ligatures such as Fira Code.",
                            sourcePos(offset)
                        )
                    else if ch == c'←':
                        nextChar(); token := LARROW
                        report.deprecationWarning(
                            em"The unicode arrow `←` is deprecated, use `<-` instead. If you still wish to display it as one character, consider using a font with programming ligatures such as Fira Code.",
                            sourcePos(offset)
                        )
                    else if isUnicodeIdentifierStart(ch):
                        putChar(ch)
                        nextChar()
                        getIdentRest()
                        recognizeInterpolationId()
                    else if isSpecial(ch):
                        putChar(ch)
                        nextChar()
                        getOperatorRest()
                    else if isSupplementary(ch, isUnicodeIdentifierStart):
                        getIdentRest()
                        recognizeInterpolationId()
                    else if isSupplementary(ch, isSpecial): getOperatorRest()
                    else:
                        error(em"illegal character '{toUnicode(ch)}'")
                        nextChar()

                fetchOther()

        private def skipComment(): Boolean =
            def appendToComment(ch: Char) = if (keepComments): currentCommentBuf.append(ch)

            def nextChar() =
                appendToComment(ch)
                self[Scanner].nextChar()

            def skipLine(): Unit =
                nextChar()
                if ((ch != CR) and (ch != LF) and (ch != SU)): skipLine()

            @tailrec def skipComment(): Unit =
                if (ch == c'/'):
                    nextChar()
                    if (ch == c'*'): nestedComment()
                    skipComment()
                else if (ch == c'*'):
                    while:
                        nextChar()
                        ch == c'*'
                    : ()
                    if (ch == c'/'): nextChar() else: skipComment()
                else if (ch == SU): incompleteInputError(em"unclosed comment")
                else:
                    nextChar()
                    skipComment()

            def nestedComment() =
                nextChar()
                skipComment()

            start = lastCharOffset

            def finishComment(): Boolean =
                if (keepComments):
                    pos = Span(start, charOffset - 1, start)
                    comment = Comment(pos, currentCommentBuf.toString)
                    currentCommentBuf.setLength(0)
                    commentBuf += comment
                    if (comment.isDocComment): addComment(comment)
                    else:
                        # "forward" doc comments over normal ones
                        getDocComment(start).foreach(addComment)
                True

            nextChar()
            if (ch == c'/'):
                skipLine()
                finishComment()
            else if (ch == c'*'):
                nextChar()
                skipComment()
                finishComment()
            else:
                # This was not a comment, remove the `/` from the buffer
                currentCommentBuf.setLength(0)
                False

        # Lookahead ---------------------------------------------------------------

        open def lookahead: TokenData =
            """ The next token after this one.
                The token is computed via fetchToken, so complex two word
                tokens such as CASECLASS are not recognized.
                Newlines and indent/unindent tokens are skipped.
                Restriction: `lookahead` is illegal if the current token is INTERPOLATIONID
            """
            if next.token == EMPTY:
                assert(token != INTERPOLATIONID)
                # INTERPOLATONIDs are followed by a string literal, which can set next
                # in peekAhead(). In that case, the following reset() would forget that token.
                peekAhead()
                reset()
            next

        open class LookaheadScanner(allowIndent: Boolean = False) extends Scanner(source, offset, allowIndent = allowIndent):
            override #[protected]# open def initialCharBufferSize = 8
            override open def languageImportContext = self[Scanner].languageImportContext

        def skipParens(multiple: Boolean = True): Unit =
            """ Skip matching pairs of `(...)` or `[...]` parentheses.
                @pre  The current token is `(` or `[`
            """
            opening = token
            nextToken()
            while token != EOF and token != opening + 1:
                if token == opening and multiple: skipParens() else: nextToken()
            nextToken()

        open def inModifierPosition(): Boolean =
            """ Is the current token in a position where a modifier is allowed?"""
            lookahead = LookaheadScanner()
            while:
                lookahead.nextToken()
                lookahead.token == NEWLINE or lookahead.isSoftModifier
            : ()
            modifierFollowers.contains(lookahead.token)

        # Identifiers ---------------------------------------------------------------

        private def getBackquotedIdent(): Unit =
            nextChar()
            getLitChars(c'`')
            if (ch == c'`'):
                nextChar()
                finishNamedToken(BACKQUOTED_IDENT, target = self)
                if (name.nn.length == 0): error(em"empty quoted identifier")
                else if (name.nn == nme.WILDCARD): error(em"wildcard invalid as backquoted identifier")
            else: error(em"unclosed quoted identifier")

        @tailrec private def getIdentRest(): Unit =
            match (ch: @switch):
            case c'A' | c'B' | c'C' | c'D' | c'E' | c'F' | c'G' | c'H' | c'I' | c'J' | c'K' | c'L' | c'M' | c'N' | c'O' | c'P' | c'Q' | c'R' | c'S' | c'T' | c'U' | c'V' | c'W' | c'X' | c'Y' | c'Z' | c'$' | c'a' | c'b' | c'c' | c'd' | c'e' | c'f' | c'g' | c'h' | c'i' | c'j' | c'k' | c'l' | c'm' | c'n' | c'o' | c'p' | c'q' | c'r' | c's' | c't' | c'u' | c'v' | c'w' | c'x' | c'y' | c'z' | c'0' | c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9':
                putChar(ch)
                nextChar()
                getIdentRest()
            case c'_':
                putChar(ch)
                nextChar()
                getIdentOrOperatorRest()
            case SU: #[ strangely enough, Character.isUnicodeIdentifierPart(SU) returns true! ]# finishNamed()
            case _:
                if isUnicodeIdentifierPart(ch):
                    putChar(ch)
                    nextChar()
                    getIdentRest()
                else if isSupplementary(ch, isUnicodeIdentifierPart): getIdentRest()
                else: finishNamed()

        @tailrec private def getOperatorRest(): Unit =
            match (ch: @switch):
            case c'~' | c'!' | c'@' | c'#' | c'%' | c'^' | c'*' | c'+' | c'-' | c'<' | c'>' | c'?' | c':' | c'=' | c'&' | c'|' | c'\\':
                putChar(ch)
                nextChar()
                getOperatorRest()
            case c'/':
                nxch = lookaheadChar()
                if nxch == c'/' or nxch == c'*': finishNamed()
                else:
                    putChar(ch)
                    nextChar()
                    getOperatorRest()
            case _:
                if isSpecial(ch):
                    putChar(ch)
                    nextChar()
                    getOperatorRest()
                else if isSupplementary(ch, isSpecial): getOperatorRest()
                else: finishNamed()

        private def getIdentOrOperatorRest(): Unit =
            if (isIdentifierPart(ch) or isSupplementary(ch, isIdentifierPart)): getIdentRest()
            else: getOperatorRest()

        open def isSoftModifier: Boolean =
            token == IDENTIFIER and:
                name = self.name.nn
                softModifierNames.contains(name) or name == nme.erased and erasedEnabled or name == nme.tracked and trackedEnabled or name == nme.update and Feature.ccEnabled
                or name == nme.consume and Feature.ccEnabled

        open def isSoftModifierInModifierPosition: Boolean = isSoftModifier and inModifierPosition()
        open def isSoftModifierInParamModifierPosition: Boolean = isSoftModifier and not lookahead.isColon
        open def canStartStatTokens = if migrateTo3: canStartStatTokens2 else: canStartStatTokens3
        open def canStartExprTokens = if migrateTo3: canStartExprTokens2 else: canStartExprTokens3

        # String Parsing -----------------------------------------------------------------

        private def unclosedStringLit(): Unit =
            error(em"unclosed string literal")
            # Recover as best we can by pretending the line has ended
            litBuf.setLength(0)
            adjustSepRegions(STRINGLIT)
            token := SEMI

        open def multiline = delimCount >= 3
        open def nextStrChar() = if delimChar == c'"': nextRawChar() else: nextChar()

        private def getStringLit() =
            getLitChars(c'"')
            if ch == c'"':
                setStrVal()
                nextChar()
                token := STRINGLIT
            else: unclosedStringLit()

        private def getMultilineStringLit(): Unit =
            if ch == delimChar:
                nextStrChar()
                if isClosingQuote():
                    setStrVal()
                    token := STRINGLIT
                else: getMultilineStringLit()
            else if ch == SU: incompleteInputError(em"unclosed multi-line string literal")
            else:
                putChar(ch)
                nextStrChar()
                getMultilineStringLit()

        # for interpolated strings
        @tailrec def getStringPart(): Unit =
            if ch == delimChar:
                if multiline:
                    nextStrChar()
                    if isClosingQuote():
                        setStrVal()
                        token := STRINGLIT
                    else: getStringPart()
                else:
                    nextChar()
                    setStrVal()
                    token := STRINGLIT
            else if ch == c'\\' and not multiline:
                putChar(ch)
                nextRawChar()
                if ch == c'"' or ch == c'\\':
                    putChar(ch)
                    nextRawChar()
                getStringPart()
            else if ch == c'$':
                def getInterpolatedIdentRest(hasSupplement: Boolean): Unit =
                    @tailrec def loopRest(): Unit =
                        if ch != SU and isUnicodeIdentifierPart(ch):
                            putChar(ch); nextRawChar()
                            loopRest()
                        else if atSupplementary(ch, isUnicodeIdentifierPart):
                            putChar(ch); nextRawChar()
                            putChar(ch); nextRawChar()
                            loopRest()
                        else: finishNamedToken(IDENTIFIER, target = next)

                    setStrVal()
                    token := STRINGPART
                    next.lastOffset := charOffset - 1
                    next.offset := charOffset - 1
                    putChar(ch); nextRawChar()
                    if hasSupplement:
                        putChar(ch)
                        nextRawChar()
                    loopRest()

                nextRawChar()
                if ch == c'$' or ch == delimChar:
                    putChar(ch)
                    nextRawChar()
                    getStringPart()
                else if ch == c'{{':
                    setStrVal()
                    token := STRINGPART
                else if isUnicodeIdentifierStart(ch) or ch == c'_': getInterpolatedIdentRest(hasSupplement = False)
                else if atSupplementary(ch, isUnicodeIdentifierStart):
                    getInterpolatedIdentRest(hasSupplement = True)
                else:
                    error(
                        em"invalid string interpolation: `$$`, `${delimChar}`, `$`ident or `$`BlockExpr expected",
                        off = charOffset - 2
                    )
                    putChar(c'$')
                    getStringPart()
            else:
                isUnclosedLiteral = not isUnicodeEscape and (ch == SU or (not multiline and (ch == CR or ch == LF)))
                if isUnclosedLiteral:
                    if multiline: incompleteInputError(em"unclosed multi-line string literal") else: unclosedStringLit()
                else:
                    putChar(ch)
                    nextStrChar()
                    getStringPart()

        private def isClosingQuote(): Boolean =
            assert(multiline)
            var seenQuotes := 1
            while seenQuotes < delimCount and ch == delimChar:
                seenQuotes += 1
                if seenQuotes == delimCount: nextChar() else: nextStrChar()
            if seenQuotes >= delimCount:
                while ch == delimChar:
                    putChar(delimChar)
                    nextChar()
                True
            else:
                while seenQuotes > 0:
                    putChar(delimChar)
                    seenQuotes -= 1
                False

        private def stringPart() =
            getStringPart()
            # don't edit the region if we recovered from a parsing error by inserting a semicolon
            if token != SEMI: currentRegion := InString(delimChar, delimCount, currentRegion)

        private def emptyString() =
            if delimChar == c"'": error(em"empty character literal (use '\\'' for single quote)")
            else:
                token := STRINGLIT
                strVal := ""

        open def eatExtraQuotes() =
            delimCount := 3
            if delimChar == c"'":
                while ch == delimChar:
                    delimCount += 1
                    nextChar()

        open def isSpecString(): Boolean =
            var i := charOffset
            while i < endIdx and buf.charAt(i) == c"'": i += 1
            Feature.magicEnabled and i + 4 < endIdx and i - charOffset >= 2 and buf.charAt(i) == c's' and buf.charAt(i + 1) == c'p' and buf.charAt(i + 2) == c'e' and buf.charAt(i + 3) == c'c'
            and (isWhitespace(buf.charAt(i + 4)) or buf.charAt(i + 4) == LF)

        open def fetchString() =
            delimCount := 1
            if token == INTERPOLATIONID:
                nextStrChar()
                if ch == delimChar:
                    if lookaheadChar() == delimChar:
                        nextStrChar()
                        nextStrChar()
                        eatExtraQuotes()
                        stringPart()
                    else:
                        nextChar()
                        emptyString()
                else: stringPart()
            else if delimChar == c"'" and isSpecString():
                token := INTERPOLATIONID
                name := nme.SPEC.asSimpleName
            else:
                nextChar()
                if ch == delimChar:
                    nextChar()
                    if ch == delimChar:
                        nextStrChar()
                        eatExtraQuotes()
                        getMultilineStringLit()
                    else: emptyString()
                else: getStringLit()

        open def fetchStringPart(r: InString) =
            delimChar := r.delimChar
            delimCount := r.delimCount
            offset := charOffset - 1
            getStringPart()

        # Literals -----------------------------------------------------------------

        #[protected]# open def getLitChar(): Unit =
            """ Copy current character into cbuf, interpreting any escape sequences,
                and advance to next character. Surrogate pairs are consumed (see check
                at fetchSingleQuote), but orphan surrogate is allowed.
            """
            if ch == c'\\':
                nextChar()
                charEscape()
            else if not isSupplementary(ch, _ => True, strict = False):
                putChar(ch)
                nextChar()

        private def charEscape(): Unit =
            var bump := True
            match ch:
            case c'b': putChar(c'\b')
            case c't': putChar(c'\t')
            case c'n': putChar(c'\n')
            case c'f': putChar(c'\f')
            case c'r': putChar(c'\r')
            case c's': putChar(c' ')
            case c'"': putChar(c'"')
            case c"'": putChar(c"'")
            case c'\\': putChar(c'\\')
            case c'u' | c'U':
                uEscape()
                bump := False
            case x if c'0' <= x and x <= c'7':
                octalEscape()
                bump := False
            case _: invalidEscape()
            if bump: nextChar()
        end charEscape

        private def uEscape(): Unit =
            while ch == c'u' or ch == c'U': nextChar()
            var i := 0
            var cp := 0
            while i < 4:
                digit = digit2int(ch, 16)
                if digit < 0:
                    error("invalid character in unicode escape sequence", charOffset - 1)
                    putChar(ch)
                    return
                shift = (3 - i) * 4
                cp += digit << shift
                nextChar()
                i += 1
            putChar(cp.asInstanceOf[Char])
        end uEscape

        private def octalEscape(): Unit =
            start = charOffset - 2
            val leadch: Char = ch
            var oct: Int := digit2int(ch, 8)
            nextChar()
            if c'0' <= ch and ch <= c'7':
                oct := oct * 8 + digit2int(ch, 8)
                nextChar()
                if leadch <= c'3' and c'0' <= ch and ch <= c'7':
                    oct := oct * 8 + digit2int(ch, 8)
                    nextChar()
            alt = if oct == LF: r"\n" else: toUnicode(oct.toChar)
            error(s"octal escape literals are unsupported: use {alt} instead", start)
            putChar(oct.toChar)
        end octalEscape

        #[protected]# open def invalidEscape(): Unit =
            error("invalid escape character", charOffset - 1)
            putChar(ch)

        private def getLitChars(delimiter: Char) =
            while (ch != delimiter and not isAtEnd and (ch != SU and ch != CR and ch != LF or isUnicodeEscape)):
                getLitChar()

        #[protected]# open def getFraction(): Unit =
            """ read fractional part and exponent of floating point number
                if one is present.
            """
            token := DECILIT
            while (c'0' <= ch and ch <= c'9' or isNumberSeparator(ch)):
                putChar(ch)
                nextChar()
            checkNoTrailingSeparator()
            if (ch == c'e' or ch == c'E'):
                lookahead = lookaheadReader()
                lookahead.nextChar()
                if (lookahead.ch == c'+' or lookahead.ch == c'-'): lookahead.nextChar()
                if (c'0' <= lookahead.ch and lookahead.ch <= c'9' or isNumberSeparator(ch)):
                    putChar(ch)
                    nextChar()
                    if (ch == c'+' or ch == c'-'):
                        putChar(ch)
                        nextChar()
                    while (c'0' <= ch and ch <= c'9' or isNumberSeparator(ch)):
                        putChar(ch)
                        nextChar()
                    checkNoTrailingSeparator()
                token := EXPOLIT
            if (ch == c'd' or ch == c'D'):
                putChar(ch)
                nextChar()
                token := DOUBLELIT
            else if (ch == c'f' or ch == c'F'):
                putChar(ch)
                nextChar()
                token := FLOATLIT
            checkNoLetter()

        open def checkNoLetter(): Unit =
            if (isIdentifierPart(ch) and ch >= c' '): error(em"Invalid literal number")

        open def getNumber(): Unit =
            """ Read a number into strVal and set base and token."""
            def checkNumberChar() =
                if not isNumberSeparator(ch) and digit2int(ch, base) < 0: error(em"invalid literal number")

            if ch == c'0':
                nextChar()
                match ch:
                case c'x' | c'X':
                    base := 16
                    nextChar()
                    checkNumberChar()
                case c'b' | c'B':
                    base := 2
                    nextChar()
                    checkNumberChar()
                case _:
                    base := 10
                    putChar(c'0')
            else: base := 10
            while (isNumberSeparator(ch) or digit2int(ch, base) >= 0):
                putChar(ch)
                nextChar()
            checkNoTrailingSeparator()
            token := INTLIT
            if (base == 10 and ch == c'.'):
                lch = lookaheadChar()
                if (c'0' <= lch and lch <= c'9'):
                    putChar(c'.')
                    nextChar()
                    getFraction()
            else:
                match (ch: @switch):
                case c'e' | c'E' | c'f' | c'F' | c'd' | c'D': if (base == 10): getFraction()
                case c'l' | c'L':
                    nextChar()
                    token := LONGLIT
                case _: ()
            checkNoTrailingSeparator()
            setStrVal()

        private def finishCharLit(): Unit =
            nextChar()
            token := CHARLIT
            setStrVal()

        open def charLitOr(op: => Token): Unit =
            " Parse character literal if current character is followed by \\',\n or follow with given op and return a symbol literal token"
            putChar(ch)
            nextChar()
            if (ch == c"'"): finishCharLit()
            else:
                token := op
                strVal := Objects.toString(name)
                litBuf.setLength(0)

        override open def toString: String =
            showTokenDetailed(token) + local:
                if identifierTokens.contains(token): s" {name}"
                else if literalTokens.contains(token): s" {strVal}"
                else: ""

        open def show: String =
            match token:
            case IDENTIFIER | BACKQUOTED_IDENT: s"id({name})"
            case CHARLIT: s"char({strVal})"
            case INTLIT: s"int({strVal}, base = {base})"
            case LONGLIT: s"long({strVal}, base = {base})"
            case FLOATLIT: s"float({strVal})"
            case DOUBLELIT: s"double({strVal})"
            case STRINGLIT: s"string({strVal})"
            case STRINGPART: s"stringpart({strVal})"
            case INTERPOLATIONID: s"interpolationid({name})"
            case SEMI: ";"
            case NEWLINE: ";"
            case NEWLINES: ";;"
            case COMMA: ","
            case COLONfollow | COLONeol: "':'"
            case _: if debugTokenStream: showTokenDetailed(token) else: showToken(token)

        #[ Resume normal scanning after XML ]#
        open def resume(lastTokenData: TokenData): Unit =
            self.copyFrom(lastTokenData)
            if (next.token != EMPTY and not ctx.reporter.hasErrors):
                error(em"unexpected end of input: possible missing '}}' in XML block")
            nextToken()

        #[ Initialization: read first char, then first token ]#
        nextChar()
        nextToken()
        currentRegion := topLevelRegion(indentWidth(offset))
    end Scanner

    abstract class Region(open val closedBy: Token):
        """ A Region indicates what encloses the current token. It can be one of the following

             InString    a string interpolation
             InParens    a pair of parentheses (...) or brackets [...]
             InBraces    a pair of braces { ... }
             Indented    a pair of <indent> ... <outdent> tokens
             InCase      a case of a match
             SingleLineLambda  the rest of a line following a `:`
        """
        def outer: Region | Null
        """ The region enclosing this one, or `null` for the outermost region"""

        open def isOutermost = outer == None
        """ Is this region the outermost region?"""

        open def enclosing: Region = outer.asInstanceOf[Region]
        """ The enclosing region, which is required to exist"""

        var knownWidth: IndentWidth | Null := None

        def indentWidth: IndentWidth =
            """ The indentation width, Zero if not known"""
            known = knownWidth
            if known == None: IndentWidth.Zero else: known

        open def proposeKnownWidth(width: IndentWidth, lastToken: Token) =
            if knownWidth == None:
                match self:
                case InParens(_, _) if lastToken != LPAREN: useOuterWidth()
                case _: knownWidth := width

        private def useOuterWidth(): Unit =
            if enclosing.knownWidth == None: enclosing.useOuterWidth()
            knownWidth := enclosing.knownWidth

        open def isClosedByUndentAt(width: IndentWidth): Boolean =
            """ Does `width` represent an undent of an enclosing indentation region?
                This is the case if there is an indentation region that goes deeper than `width`
                and that is enclosed in a region that contains `width` as an indentation width.
            """
            match self:
            case (_: Indented): not isOutermost and width <= indentWidth and enclosing.coversIndent(width)
            case _: enclosing.isClosedByUndentAt(width)

        #[protected]# open def coversIndent(w: IndentWidth): Boolean =
            """ A region "covers" an indentation with `width` if it has `width` as known
                indentation width (either as primary, or in case of an Indent region as
                alternate width).
            """
            knownWidth != None and w == indentWidth

        private var myCommasExpected: Boolean := False

        inline def withCommasExpected[T](inline op: => T): T =
            saved = myCommasExpected
            myCommasExpected := True
            res = op
            myCommasExpected := False
            res

        open def commasExpected = myCommasExpected

        open def commasExpectedInEnclosing: Boolean =
            commasExpected or self.matchWith:
                case (r: Indented): not r.isOutermost and r.outer.nn.commasExpectedInEnclosing
                case _: False

        open def toList: List[Region] =
            outer = self.outer
            self :: (if outer == None: Nil else: outer.toList)

        private def delimiter =
            match self:
            case (_: InString): "}(in string)"
            case InParens(LPAREN, _): ")"
            case InParens(LBRACKET, _): "]"
            case (_: InBraces): "}"
            case (_: InCase): "=>"
            case (_: Indented): "UNDENT"
            case (_: SingleLineLambda): "end of single-line lambda"

        open def visualize: String =
            """ Show open regions as list of lines with decreasing indentations"""
            toList.map(r => s"{r.indentWidth.toPrefix}{r.delimiter}").mkString("\n")

        override open def toString: String =
            toList.map(r => s"({r.indentWidth}, {r.delimiter})").mkString(" in ")
    end Region

    case class InString(delimChar: Char, delimCount: Int, outer: Region) extends Region(RBRACE)
    case class InParens(prefix: Token, outer: Region) extends Region(prefix + 1)
    case class InBraces(outer: Region) extends Region(RBRACE)
    case class InCase(outer: Region) extends Region(OUTDENT)
    case class SingleLineLambda(outer: Region) extends Region(ENDlambda)

    case class Indented(width: IndentWidth, prefix: Token, outer: Region | Null) extends Region(OUTDENT):
        """ A class describing an indentation region.
            @param width   The principal indentation width
            @param prefix  The token before the initial <indent> of the region
        """
        knownWidth := width

        var otherIndentWidths: Set[IndentWidth] := Set.empty
        """ Other indendation widths > width of lines in the same region"""

        override def coversIndent(w: IndentWidth) = width == w or otherIndentWidths.contains(w)
    end Indented

    def topLevelRegion(width: IndentWidth) = Indented(width, EMPTY, None)

    enum IndentWidth:
        case Run(ch: Char, n: Int)
        case Conc(l: IndentWidth, r: Run)

        def <=(that: IndentWidth): Boolean =
            match self:
            case Run(ch1, n1):
                match that:
                case Run(ch2, n2): n1 <= n2 and (ch1 == ch2 or n1 == 0)
                case Conc(l, r): self <= l
            case Conc(l1, r1):
                match that:
                case Conc(l2, r2): l1 == l2 and r1 <= r2
                case _: False

        def <(that: IndentWidth): Boolean = self <= that and not (that <= self)

        def advance(buf: String, start: Int): Int =
            match self:
            case Run(ch, n):
                if start + n > buf.length: -1
                else:
                    var i := 0
                    while i < n and buf.charAt(start + i) == ch: i += 1
                    if i < n: -1 else: n
            case Conc(w1, w2):
                len1 = w1.advance(buf, start)
                if len1 < 0: len1 else: w2.advance(buf, start + len1)

        def isClose(that: IndentWidth): Boolean =
            """ Does `this` differ from `that` by not more than a single space?"""
            match self:
            case Run(ch1, n1):
                match that:
                case Run(ch2, n2): ch1 == ch2 and ch1 != c'\t' and (n1 - n2).abs <= 1
                case Conc(l, r): False
            case Conc(l1, r1):
                match that:
                case Conc(l2, r2): l1 == l2 and r1.isClose(r2)
                case _: False

        def toPrefix: String =
            match self:
            case Run(ch, n): ch.toString * n
            case Conc(l, r): l.toPrefix + r.toPrefix

        def toPrefixSize: Int =
            match self:
            case Run(ch, n): n
            case Conc(l, r): l.toPrefixSize + r.toPrefixSize

        override def toString: String =
            def kind(ch: Char) =
                match ch:
                case c' ': "space"
                case c'\t': "tab"
                case _: s"'{ch}'-character"

            match self:
            case Run(ch, n): s"{n} {kind(ch)}{if (n == 1): "" else: "s"}"
            case Conc(l, r): s"{l}, {r}"

    object IndentWidth:
        private inline val MaxCached = 40
        private val spaces = Array.tabulate(MaxCached + 1)(new Run(c' ', _))
        private val tabs = Array.tabulate(MaxCached + 1)(new Run(c'\t', _))

        def Run(ch: Char, n: Int): Run =
            if (n <= MaxCached and ch == c' '): spaces(n)
            else if (n <= MaxCached and ch == c'\t'): tabs(n)
            else: new Run(ch, n)

        val Zero = Run(c' ', 0)

    # ------------- keyword configuration -----------------------------------

    private val kwMap = buildKeywordMap(keywords)
