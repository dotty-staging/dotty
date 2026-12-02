# package dotty.tools
# package dotc
# package magic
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
from .Tokens import *
from scala.annotation import switch, tailrec
from scala.collection import mutable
from .config import Feature
from .reporting import *
from .Character import isUnicodeIdentifierPart, isUnicodeIdentifierStart, isValidCodePoint, toCodePoint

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

        var rawString := False
        """ is the string being read a raw string `r"..."`, whose escapes are not processed?"""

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
            self.rawString := td.rawString

        open def isStatSep = token == NEWLINE or token == SEMI
        open def isIdent = token == IDENTIFIER or token == BACKQUOTED_IDENT
        open def isIdent(name: Name) = token == IDENTIFIER and (self.name `eq` name)

        open def isAfterLineEnd: Boolean = lineOffset >= 0
        """ Is current token first one after a newline?"""

        open def isOperator =
            """ op               ::=  symid
                                   |  ‘`’ { charNoBackQuoteOrNewline | escapeSeq } ‘`’
                symid            ::=  opchar {opchar}
            """
            token == BACKQUOTED_IDENT or token == IDENTIFIER and isOperatorPart(name.nn.head)

        open def isArrow = arrowTokens.contains(token)
        open def isFatArrow = token == ARROW or token == CTXARROW
        open def isRegularArrow = token == ARROW or token == THINARROW
        open def isBoundName = token == IDENTIFIER or token == USCORE

    open class Scanner(source: SourceFile, override open val startFrom: Offset = 0, limit: Offset = -1)(using Context) extends StringReader, TokenData:
        open val buf: String = source.textContent()
        open val endIdx = if limit >= 0 and limit < buf.length: limit else: buf.length

        # Errors -----------------------------------------------------------------

        var errOffset: Offset := NoOffset
        """ the last error offset"""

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

        inline def finishNamed(): Unit = finishNamedToken(IDENTIFIER)
        """ Finish an IDENTIFIER with `this.name`."""

        open def finishNamedToken(idtoken: Token): Unit =
            """ Clear buffer and set name and token.
                If `target` is different from `this`, don't treat identifiers as end tokens.
            """
            idname = termName(litBuf.toString)
            litBuf.setLength(0)
            name := idname
            token := if idtoken == IDENTIFIER: kwMap.getOrElse(idname, IDENTIFIER) else: idtoken

        open def setStrVal(): Unit =
            """ Clear buffer and set string"""
            strVal := litBuf.toString
            litBuf.setLength(0)

        inline def isNumberSeparator(c: Char): Boolean = c == c'_'
        open def removeNumberSeparators(s: String): String = s.replace("_", "")

        # disallow trailing numeric separator char, but continue lexing
        open def checkNoTrailingSeparator(): Unit =
            if not litBuf.isEmpty and isNumberSeparator(litBuf.charAt(litBuf.length - 1)):
                errorButContinue(em"trailing separator is not allowed", offset + litBuf.length - 1)

        open val keepComments = not ctx.settings.XdropComments.value

        private[Scanners] var allowLeadingInfixOperators := True
        """ A switch whether operators at the start of lines can be infix operators"""

        var debugTokenStream := False
        open val showLookAheadOnDebug = False
        #TODO Move to Parser?
        private var myLanguageImportContext: Context := ctx
        open def languageImportContext = myLanguageImportContext
        def languageImportContext_=(c: Context) = myLanguageImportContext := c
        #[ A Buffer for comments ]#
        private val commentBuf = new mutable.ListBuffer[Comment]

        open def comments: List[Comment] = commentBuf.toList
        """ Return a list of all the comments"""

        private val currentCommentBuf = java.lang.StringBuilder(initialCharBufferSize)
        """ A buffer for comments"""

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
                or (currentRegion `eq` lastRegion) and (isStatSep or closingParens.contains(token) and lastRegion.existsEnclosing(_.closedBy == token) or token == COMMA and lastRegion.existsEnclosing(_.commasExpected) or token == DEDENT and indentWidth(offset) < lastKnownIndentWidth)

            # stop at DEDENT if the new indentwidth is smaller than the indent width of
            # currentRegion. This corrects for the problem that sometimes we don't see an INDENT
            # when skipping and therefore might erroneously end up syncing on a nested DEDENT.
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
            if token == DEDENT: dropUntil(_.isInstanceOf[Indented])
            skipping := False

        # Get next token ------------------------------------------------------------

        open def skipToken(): Offset =
            """ read next token and return last offset"""
            off = offset
            nextToken()
            off

        private inline def dropUntil(inline matches: Region => Boolean): Unit =
            while not matches(currentRegion) and not currentRegion.isOutermost:
                currentRegion := currentRegion.enclosing

        open def adjustRegions(lastToken: Token): Unit =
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
            case DEDENT:
                match currentRegion:
                case (r: Indented) if not r.isOutermost: currentRegion := r.enclosing
                case _: ()
            case STRINGLIT:
                match currentRegion:
                case InString(_, _, _, outer): currentRegion := outer
                case _: ()
            case _: ()

        private def getNextToken(lastToken: Token): Unit =
            """ Read a token or copy it from `next` tokenData"""
            if next.token == EMPTY:
                lastOffset := lastCharOffset
                match currentRegion:
                case (r: InString) if lastToken != STRINGPART: fetchStringPart(r)
                case _: fetchToken()
                if token == ERROR: adjustRegions(STRINGLIT)  # make sure we exit enclosing string literal
            else:
                self.copyFrom(next)
                next.token := EMPTY

        open def nextToken(): Unit =
            """ Produce next token, filling TokenData fields of Scanner."""
            lastToken = token
            adjustRegions(lastToken)
            getNextToken(lastToken)
            if isAfterLineEnd: handleNewLine(lastToken)
            postProcessToken()
            printState()

        private def postProcessToken(): Unit =
            match token:
            case CASE: if lookahead.token == CLASS or lookahead.token == OBJECT: token := IDENTIFIER
            case COMMA: skipTrailingComma()
            case RBRACE | RPAREN | RBRACKET: closeIndented()
            case EOF: if not source.maybeIncomplete: closeIndented()
            case _: ()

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
                   token that can start an expression in the same line.
                   Capturing arrows ->{...} and ?->{...} also count.
            """
            allowLeadingInfixOperators and isOperator and (isWhitespace(ch) or ch == LF or (token == THINARROW or token == THINCTXARROW) and ch == c'{{') and not pastBlankLine and:
                # Is current lexeme  assumed to start an expression?
                # This is the case if the lexime is one of the tokens that
                # starts an expression or it is a COLON. Furthermore, if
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
                    (canStartExprTokens.contains(lexeme.token) or lexeme.token == COLON)
                    and (not lexeme.isOperator or nme.raw.isUnary(lexeme.name))

                lookahead = LookaheadScanner()
                lookahead.allowLeadingInfixOperators := False
                # force a NEWLINE a after current token if it is on its own line
                lookahead.nextToken()
                assumeStartsExpr(lookahead)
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
            """ Handle newlines, possibly inserting an INDENT, DEDENT, NEWLINE, or NEWLINES token
                in front of the current token. This depends on whether indentation is significant or not.

                Indentation is _significant_ if we are not inside a
                {...}, [...], (...), case ... => pair, nor in a if/while condition
                (i.e. currentRegion is empty).

                There are three rules:

                 1. Insert NEWLINE if

                    - the closest enclosing sepRegion is { ... } or for ... do/yield,
                       or we are on the toplevel, i.e. currentRegion is empty, and
                    - the previous token can end a statement, and
                    - the current token can start a statement, and
                    - the current token is not a leading infix operator, and
                    - if indentation is significant then the current token starts at the current
                      indentation width or to the right of it.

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

                 3. Insert DEDENT if

                    - indentation is significant, and
                    - the indentation of the current token is strictly less than the
                      previous indentation width,

                    Inserting an DEDENT closes an indentation region. In this case, issue an error if
                    the indentation of the current token does not match the indentation of some previous
                    line in an enclosing indentation region.

                    If a token is inserted and consumed, the original source token is still considered to
                    start a new line, so the process that inserts an DEDENT might repeat several times.

                Indentation widths are strings consisting of spaces and tabs, ordered by the prefix relation.
                I.e. `a <= b` iff `b.startsWith(a)`. If indentation is significant it is considered an error
                if the current indentation width and the indentation of the current token are incomparable.
            """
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

            inline def isContinuingParenthesis =
                """ Does this line start with a parnethesis/bracket/brace that is seen
                    as a continuation of the previous line? This is the case if the
                    new line is indented relative to the previous one and there is
                    no empty line in between.
                """
                openParensTokens.contains(token) and lastWidth < nextWidth and not pastBlankLine

            match currentRegion:
            case (r: Indented):
                lastWidth := r.width
                indentPrefix := r.prefix
            case (_: InString): ()
            case r:
                #r.proposeKnownWidth(nextWidth, lastToken)
                lastWidth := r.indentWidth

            def newlineIsSeparatingIn(r: Region): Boolean =
                match r:
                case (r: Indented): lastWidth <= nextWidth or r.isOutermost
                case (r: InBraces): True
                case (r: (InString | InParens)): False

            # can emit DEDENT if line is not non-empty blank line at EOF
            inline def isTrailingBlankLine: Boolean =
                token == EOF and:
                    end = endIdx - 1  # take terminal NL as empty last line
                    prev = buf.lastIndexWhere(not isWhitespace(_), end = end)
                    prev < 0 or end - prev > 0 and isLineBreakChar(buf.charAt(prev))

            inline def canDedent: Boolean =
                lastToken != INDENT and not statCtdTokens.contains(lastToken) and not isTrailingBlankLine

            if newlineIsSeparatingIn(currentRegion) and canEndStatTokens.contains(lastToken) and canStartStatTokens.contains(token) and not isLeadingInfixOperator(nextWidth) and not isContinuingParenthesis:
                insert(NEWLINE, lineOffset)
            else if nextWidth < lastWidth:
                if currentRegion.isOutermost: if nextWidth < lastWidth: currentRegion := topLevelRegion(nextWidth)
                else if canDedent:
                    match currentRegion:
                    case (r: Indented):
                        insert(DEDENT, offset)
                        handleNewIndentWidth(r.enclosing, ir =>
                            if next.token == DOT and not nextWidth.isClose(r.indentWidth) and not nextWidth.isClose(ir.indentWidth):
                                ir.otherIndentWidths += nextWidth
                            else:
                                lw = lastWidth
                                errorButContinue:
                                    em"The start of this line does not match any of the previous indentation widths.\n                        |Indentation width of current line : {nextWidth}\n                        |This falls between previous widths: {ir.width} and {lw}"
                        )
                    case r:
                        if skipping: if r.enclosing.isClosedByUndentAt(nextWidth): insert(DEDENT, offset)
                        else if r.isInstanceOf[InBraces] and not closingRegionTokens.contains(token):
                            report.warning(em"Line is indented too far to the left, or a `}}` is missing", sourcePos())
            else if lastWidth < nextWidth:
                if canStartIndentTokens.contains(lastToken):
                    currentRegion := Indented(nextWidth, lastToken, currentRegion)
                    insert(INDENT, offset)
            else if lastWidth != nextWidth:
                lw = lastWidth
                errorButContinue(spaceTabMismatchMsg(lw, nextWidth))
            if token != DEDENT: handleNewIndentWidth(currentRegion, _.otherIndentWidths += nextWidth)
        end handleNewLine

        open def spaceTabMismatchMsg(lastWidth: IndentWidth, nextWidth: IndentWidth): Message =
            em"Incompatible combinations of tabs and spaces in indentation prefixes.\n          |Previous indent : {lastWidth}\n          |Latest indent   : {nextWidth}"

        open def observeDedented(): Unit =
            """ Insert an <DEDENT> token if next token closes an indentation region.
                or next token is a comma and we expect a comma in an outer region.
            """
            match currentRegion:
            case (r: Indented) if not r.isOutermost and (acceptDedentTokens.contains(token) or token == COMMA and r.outer.nn.commasExpectedInEnclosing) and next.token == EMPTY:
                insert(DEDENT, offset)
            case _: ()

        open def peekAhead() =
            prev.copyFrom(self)
            getNextToken(token)

        open def reset() =
            next.copyFrom(self)
            self.copyFrom(prev)

        open def closeIndented() =
            match currentRegion:
            case (r: Indented) if not r.isOutermost: insert(DEDENT, offset)
            case _: ()

        open def skipTrailingComma() =
            if closingParens.contains(currentRegion.closedBy) and currentRegion.commasExpected:
                peekAhead()
                if isAfterLineEnd and closingParens.contains(token):
                    # encountered a trailing comma
                    # reset only the lastOffset
                    # so that the tree's span is correct
                    lastOffset := prev.lastOffset
                else: reset()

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

        # f"\\u$c%04x" or f"${"\\"}u$c%04x"
        private def toUnicode(c: Char): String =
            s = c.toInt.toHexString
            "\\u" + "0" * (4 - s.length) + s

        inline def recognizeInterpolationId() =
            if (ch == c'"' or ch == c"'") and token == IDENTIFIER: token := INTERPOLATIONID

        #[protected]# def fetchToken(): Unit =
            """ read next token, filling TokenData fields of Scanner."""
            offset := charOffset - 1
            rawString := False
            lineOffset := if (lastOffset < lineStartOffset): lineStartOffset else: -1
            match (ch: @switch):
            case c' ' | c'\t' | CR | LF | FF:
                nextChar()
                fetchToken()
            case c'A' | c'B' | c'C' | c'D' | c'E' | c'F' | c'G' | c'H' | c'I' | c'J' | c'K' | c'L' | c'M' | c'N' | c'O' | c'P' | c'Q' | c'R' | c'S' | c'T' | c'U' | c'V' | c'W' | c'X' | c'Y' | c'Z' | c'$' | c'_' | c'a' | c'b' | c'c' | c'd' | c'e' | c'f' | c'g' | c'h' | c'i' | c'j' | c'k' | c'l' | c'm' | c'n' | c'o' | c'p' | c'q' | c'r' | c's' | c't' | c'u' | c'v' | c'w' | c'x' | c'y' | c'z':
                putChar(ch)
                nextChar()
                getIdentRest()
                recognizeInterpolationId()
            case c'~' | c'!' | c'@' | c'%' | c'/' | c'^' | c'*' | c'+' | c'-' | #['<' | ]# c'<' | c'>' | c'?' | c':' | c'=' | c'&' | c'|' | c'\\':
                putChar(ch)
                nextChar()
                getOperatorRest()
            case c'#':
                skipComment()
                fetchToken()
            case c'0' | c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9': getNumber()
            case c'`': getBackquotedIdent()
            case c'"' | c"'": fetchString()
            case c'.':
                nextChar()
                if c'0' <= ch and ch <= c'9':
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
                case InBraces(InString(_, count, _, _)) if count >= 3: nextRawChar()
                case _: nextChar()
                token := RBRACE
            case c'[':
                nextChar()
                token := LBRACKET
            case c']':
                nextChar()
                token := RBRACKET
            case SU:
                if isAtEnd: token := EOF
                else:
                    error(em"illegal character")
                    nextChar()
            case _:
                def fetchOther() =
                    if isUnicodeIdentifierStart(ch):
                        putChar(ch)
                        nextChar()
                        getIdentRest()
                        recognizeInterpolationId()
                    else if isSpecial(ch):
                        putChar(ch)
                        nextChar()
                        getOperatorRest()
                    else:
                        error(em"illegal character '{toUnicode(ch)}'")
                        nextChar()

                fetchOther()

        private def skipComment(): Unit =
            def appendToComment(ch: Char) = if keepComments: currentCommentBuf.append(ch)

            def nextCommentChar() =
                appendToComment(ch)
                nextChar()

            def skipLineComment() = while ch != CR and ch != LF and ch != SU: nextCommentChar()

            @tailrec def skipBlockComment(): Unit =
                if ch == c'#':
                    nextCommentChar()
                    if ch == c'[': nestedComment()
                    skipBlockComment()
                else if ch == c']':
                    while:
                        nextCommentChar()
                        ch == c']'
                    : ()
                    if ch == c'#': nextCommentChar() else: skipBlockComment()
                else if (ch == SU): incompleteInputError(em"unclosed block comment #[...")
                else:
                    nextCommentChar()
                    skipBlockComment()

            def nestedComment() =
                nextCommentChar()
                skipBlockComment()

            start = lastCharOffset
            nextCommentChar()
            if ch == c'[':
                nextCommentChar()
                skipBlockComment()
            else: skipLineComment()
            if keepComments:
                pos = Span(start, charOffset - 1, start)
                comment = Comment(pos, currentCommentBuf.toString)
                currentCommentBuf.setLength(0)
                commentBuf += comment
        end skipComment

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

        open class LookaheadScanner extends Scanner(source, offset):
            override #[protected]# open def initialCharBufferSize = 8
            override open def languageImportContext = self[Scanner].languageImportContext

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
                finishNamedToken(BACKQUOTED_IDENT)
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
                else: finishNamed()

        @tailrec private def getOperatorRest(): Unit =
            match (ch: @switch):
            case c'~' | c'!' | c'@' | c'%' | c'/' | c'^' | c'*' | c'+' | c'-' | c'<' | c'>' | c'?' | c':' | c'=' | c'&' | c'|' | c'\\':
                putChar(ch)
                nextChar()
                getOperatorRest()
            case _ if isSpecial(ch):
                putChar(ch)
                nextChar()
                getOperatorRest()
            case _: finishNamed()

        private def getIdentOrOperatorRest(): Unit =
            if isIdentifierPart(ch): getIdentRest() else: getOperatorRest()

        open def isSoftModifier: Boolean = token == IDENTIFIER and softModifierNames.contains(name.nn)
        open def isSoftModifierInModifierPosition: Boolean = isSoftModifier and inModifierPosition()

        open def isEndMarker: Boolean =
            """ Is current token the soft keyword `end` followed by an identifier, both
                together on a separate line?
            """
            isIdent(nme.end) and isAfterLineEnd and:
                endLine = source.offsetToLine(offset)
                lookahead = new LookaheadScanner
                lookahead.nextToken()
                lookahead.isIdent and source.offsetToLine(lookahead.offset) == endLine and:
                    lookahead.nextToken()
                    lookahead.token == EOF or source.offsetToLine(lookahead.offset) > endLine

        # String Parsing -----------------------------------------------------------------

        open def isRaw = rawString

        private def unclosedStringLit(): Unit =
            error(em"unclosed string literal")
            # Recover as best we can by pretending the line has ended
            litBuf.setLength(0)
            adjustRegions(STRINGLIT)
            token := SEMI

        open def multiline = delimCount >= 3
        open def nextStrChar() = if isRaw: nextRawChar() else: nextChar()

        private def getStringLit() =
            getLitChars(delimChar)
            if ch == delimChar:
                setStrVal()
                nextChar()
                token := STRINGLIT
            else: unclosedStringLit()

        private def getMultilineStringLit(): Unit =
            if ch == delimChar:
                if getClosingQuote():
                    setStrVal()
                    token := STRINGLIT
                else: getMultilineStringLit()
            else if ch == SU: incompleteInputError(em"unclosed multi-line string literal")
            else:
                getLitChar()
                getMultilineStringLit()

        # for interpolated strings
        @tailrec def getStringPart(): Unit =
            if ch == delimChar:
                if getClosingQuote():
                    setStrVal()
                    token := STRINGLIT
                else: getStringPart()
            else if ch == SU: incompleteInputError(em"unclosed multi-line string literal")
            else if ch == c'{{':
                if lookaheadRawChar() == c'{{':
                    nextChar()
                    getLitChar()
                    getStringPart()
                else:
                    setStrVal()
                    token := STRINGPART
            else:
                if ch == c'}}' and lookaheadRawChar() == c'}}': nextChar()
                getLitChar()
                getStringPart()

        private def getClosingQuote(): Boolean =
            if multiline:
                nextStrChar()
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
            else:
                nextChar()
                True

        private def stringPart() =
            getStringPart()
            # don't edit the region if we recovered from a parsing error by inserting a semicolon
            if token != SEMI: currentRegion := InString(delimChar, delimCount, rawString, currentRegion)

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
            delimChar := ch
            delimCount := 1
            rawString := token == INTERPOLATIONID and name.nn == nme.r
            if token == INTERPOLATIONID:
                nextStrChar()
                if ch == delimChar:
                    if lookaheadRawChar() == delimChar:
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
                nextStrChar()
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
            rawString := r.raw
            offset := charOffset - 1
            getStringPart()

        # Literals -----------------------------------------------------------------

        #[protected]# open def getLitChar(): Unit =
            """ Copy current character into cbuf, interpreting any escape sequences,
                and advance to next character.
            """
            if ch == c'\\' and not isRaw:
                nextChar()
                charEscape()
            else:
                putChar(ch)
                nextStrChar()

        private def charEscape(): Unit =
            match ch:
            case c'x': hexEscape(2)
            case c'u': hexEscape(4)
            case c'U': hexEscape(8)
            case _:
                match ch:
                case c'"': putChar(c'"')
                case c"'": putChar(c"'")
                case c'\\': putChar(c'\\')
                case c'a': putChar(0x07)
                case c'b': putChar(c'\b')
                case c'f': putChar(c'\f')
                case c'n': putChar(c'\n')
                case c'r': putChar(c'\r')
                case c't': putChar(c'\t')
                case c'v': putChar(0x0B)
                case _: error(em"invalid escape character", charOffset - 1)
                nextChar()

        private def hexEscape(count: Int): Unit =
            var n := count
            var cp := 0
            nextStrChar()
            var digit := digit2int(ch, 16)
            while n > 0 and digit >= 0:
                cp := cp << 4 | digit
                nextStrChar()
                digit := digit2int(ch, 16)
                n -= 1
            if n > 0:
                unicode = if count == 2: "" else: "unicode "
                error(em"invalid character in {unicode}escape sequence", charOffset - 1)
            else if not Character.isValidCodePoint(cp):
                error(em"invalid code point in unicode escape sequence", charOffset - 1)
            else:
                # a code point above 0xFFFF, from `\U`, is two UTF-16 chars
                for c in Character.toChars(cp): putChar(c)

        private def getLitChars(delimiter: Char) =
            while (ch != delimiter and not isAtEnd and (ch != SU and ch != CR and ch != LF or isUnicodeEscape)):
                getLitChar()

        private def getDigits(base: Int): Unit =
            while digit2int(ch, base) >= 0 or isNumberSeparator(ch):
                putChar(ch)
                nextChar()
            checkNoTrailingSeparator()

        #[protected]# open def getFraction(): Unit =
            """ read fractional part and exponent of floating point number
                if one is present.
            """
            token := DECILIT
            getDigits(10)
            if ch == c'e' or ch == c'E':
                putChar(ch)
                nextChar()
                if ch == c'+' or ch == c'-':
                    putChar(ch)
                    nextChar()
                if c'0' <= ch and ch <= c'9': getDigits(10) else: error(em"Invalid floating point number")
                token := EXPOLIT

        open def getNumber(): Unit =
            """ Read a number into strVal and set base and token.
                @pre:  ch in 0..9
            """
            base := 10
            if ch == c'0':
                match lookaheadRawChar():
                case c'x' | c'X':
                    base := 16
                    nextChar()
                    nextChar()
                case c'b' | c'B':
                    base := 2
                    nextChar()
                    nextChar()
                case _: ()
            getDigits(base)
            if litBuf.isEmpty: error(em"invalid number literal")
            token := INTLIT
            if ch == c'.' and base == 10 and digit2int(lookaheadRawChar(), 10) >= 0:
                putChar(c'.')
                nextChar()
                getFraction()
            else if (ch == c'e' or ch == c'E') and base == 10: getFraction()
            if (isIdentifierPart(ch) and ch >= c' '): error(em"Invalid literal number")
            setStrVal()

        override open def toString: String =
            showTokenDetailed(token) + local:
                if identifierTokens.contains(token): s" {name}"
                else if literalTokens.contains(token): s" {strVal}"
                else: ""

        open def show: String =
            match token:
            case IDENTIFIER | BACKQUOTED_IDENT: s"id({name})"
            case INTLIT: s"int({strVal}, base = {base})"
            case DECILIT: s"float({strVal})"
            case EXPOLIT: s"double({strVal})"
            case STRINGLIT: s"string({strVal})"
            case STRINGPART: s"stringpart({strVal})"
            case INTERPOLATIONID: s"interpolationid({name})"
            case NEWLINE: "';'"
            case _: if debugTokenStream: showTokenDetailed(token) else: showToken(token)

        #[ Initialization: read first char, then first token ]#
        nextChar()
        nextToken()
        currentRegion := topLevelRegion(indentWidth(offset))
    end Scanner

    trait Region(open val closedBy: Token):
        """ A Region indicates what encloses the current token. It can be one of the following

             InString    a string interpolation
             InParens    a pair of parentheses (...) or brackets [...]
             InBraces    a pair of braces { ... }
             Indented    a pair of <indent> ... <DEDENT> tokens
        """
        def outer: Region | Null
        """ The region enclosing this one, or `null` for the outermost region"""

        open def isOutermost = outer == None
        """ Is this region the outermost region?"""

        open def enclosing: Region = outer.asInstanceOf[Region]
        """ The enclosing region, which is required to exist"""

        open def isClosedBy(tokens: *Token): Boolean = tokens.exists(closedBy == _)
        var knownWidth: IndentWidth | Null := None

        def indentWidth: IndentWidth =
            """ The indentation width, Zero if not known"""
            known = knownWidth
            if known == None: IndentWidth.Zero else: known

        # TODO: Make knownWidth immutable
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
        private var myColonExpected: Boolean := False

        inline def withCommasExpected[T](inline op: => T): T =
            saved = myCommasExpected
            myCommasExpected := True
            res = op
            myCommasExpected := saved
            res

        open def commasExpected = myCommasExpected

        inline def withColonExpected[T](inline op: => T): T =
            """ Evaluate `op` where a `:` is expected to follow, as in a condition
                or a selector before a suite. This disables colon-application `f: ...`.
            """
            saved = myColonExpected
            myColonExpected := True
            res = op
            myColonExpected := saved
            res

        open def colonExpected = myColonExpected

        open def commasExpectedInEnclosing: Boolean =
            commasExpected or self.matchWith:
                case (r: Indented): not r.isOutermost and r.outer.nn.commasExpectedInEnclosing
                case _: False

        def findEnclosing(p: Region => Boolean): Region | Null =
            if p(self): self
            else if outer == None: None
            else: outer.nn.findEnclosing(p)

        def existsEnclosing(p: Region => Boolean): Boolean = findEnclosing(p) != None

        open def toList: List[Region] =
            outer = self.outer
            self :: (if outer == None: Nil else: outer.toList)

        private def delimiter =
            match self:
            case (_: InString): "}(in string)"
            case InParens(LPAREN, _): ")"
            case InParens(LBRACKET, _): "]"
            case (_: InBraces): "}"
            case (_: Indented): "DEDENT"

        open def visualize: String =
            """ Show open regions as list of lines with decreasing indentations"""
            toList.map(r => s"{r.indentWidth.toPrefix}{r.delimiter}").mkString("\n")

        override open def toString: String =
            toList.map(r => s"({r.indentWidth}, {r.delimiter})").mkString(" in ")
    end Region

    case class InString(delimChar: Char, delimCount: Int, raw: Boolean, outer: Region) extends Region(RBRACE)
    case class InParens(prefix: Token, outer: Region) extends Region(prefix + 1)
    case class InBraces(outer: Region) extends Region(RBRACE)

    case class Indented(width: IndentWidth, prefix: Token, outer: Region | Null) extends Region(DEDENT):
        """ A class describing an indentation region.
            @param width   The principal indentation width
            @param prefix  The token before the initial <indent> of the region
        """
        knownWidth := width

        var otherIndentWidths: Set[IndentWidth] := Set()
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
