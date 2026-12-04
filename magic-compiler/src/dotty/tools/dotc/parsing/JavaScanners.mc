# package dotty.tools
# package dotc
# package parsing
from .core.Contexts import *
from .core.Names import SimpleName
from .Scanners import *
from .util import SourceFile
from .JavaTokens import *
from scala.annotation import switch, tailrec
from .util.Chars import *
from .PartialFunction import cond
from .core.Decorators import em

object JavaScanners:
    open class JavaScanner(source: SourceFile, override open val startFrom: Offset = 0, limit: Offset = -1)(using Context) extends ScannerCommon(source, limit):
        override open def decodeUni: Boolean = True
        open def toToken(name: SimpleName): Token = kwMap.getOrElse(name, IDENTIFIER)
        private class JavaTokenData0 extends TokenData

        open val next: TokenData = new JavaTokenData0
        """ we need one token lookahead"""

        open val prev: TokenData = new JavaTokenData0

        # Get next token ------------------------------------------------------------

        open def nextToken(): Unit =
            if next.token == EMPTY:
                lastOffset := lastCharOffset
                fetchToken()
            else:
                self.copyFrom(next)
                next.token := EMPTY

        open def lookaheadToken: Int =
            lookAhead()
            t = token
            reset()
            t

        open def lookAhead() =
            prev.copyFrom(self)
            nextToken()

        open def reset() =
            next.copyFrom(self)
            self.copyFrom(prev)

        open class LookaheadScanner extends JavaScanner(source, startFrom = charOffset - 1):
            override #[protected]# open def initialize(): Unit = nextChar()

        private def fetchToken(): Unit =
            """ read next token"""
            offset := charOffset - 1
            match ch:
            case c' ' | c'\t' | CR | LF | FF:
                nextChar()
                fetchToken()
            case _:
                match (ch: @switch):
                case c'A' | c'B' | c'C' | c'D' | c'E' | c'F' | c'G' | c'H' | c'I' | c'J' | c'K' | c'L' | c'M' | c'N' | c'O' | c'P' | c'Q' | c'R' | c'S' | c'T' | c'U' | c'V' | c'W' | c'X' | c'Y' | c'Z' | c'$' | c'_' | c'a' | c'b' | c'c' | c'd' | c'e' | c'f' | c'g' | c'h' | c'i' | c'j' | c'k' | c'l' | c'm' | c'n' | c'o' | c'p' | c'q' | c'r' | c's' | c't' | c'u' | c'v' | c'w' | c'x' | c'y' | c'z':
                    putChar(ch)
                    nextChar()
                    getIdentRest()
                case c'0':
                    putChar(ch)
                    nextChar()
                    if (ch == c'x' or ch == c'X'):
                        nextChar()
                        base := 16
                    else: base := 8
                    getNumber()
                case c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9':
                    base := 10
                    getNumber()
                case c'"':
                    nextChar()
                    if ch != c'"':  # "..." non-empty string literal
                        while ch != c'"' and (isUnicodeEscape or ch != CR and ch != LF and ch != SU): getlitch()
                        if ch == c'"':
                            token := STRINGLIT
                            setStrVal()
                            nextChar()
                        else: error(em"unclosed string literal")
                    else:
                        nextChar()
                        if ch != c'"':  # "" empty string literal
                            token := STRINGLIT
                            setStrVal()
                        else:
                            nextChar()
                            getTextBlock()
                case c"'":
                    nextChar()
                    getlitch()
                    if (ch == c"'"):
                        nextChar()
                        token := CHARLIT
                        setStrVal()
                    else: error(em"unclosed character literal")
                case c'=':
                    token := EQUALS
                    nextChar()
                    if (ch == c'='):
                        token := EQEQ
                        nextChar()
                case c'>':
                    token := GT
                    nextChar()
                    if (ch == c'='):
                        token := GTEQ
                        nextChar()
                    else if (ch == c'>'):
                        token := GTGT
                        nextChar()
                        if (ch == c'='):
                            token := GTGTEQ
                            nextChar()
                        else if (ch == c'>'):
                            token := GTGTGT
                            nextChar()
                            if (ch == c'='):
                                token := GTGTGTEQ
                                nextChar()
                case c'<':
                    token := LT
                    nextChar()
                    if (ch == c'='):
                        token := LTEQ
                        nextChar()
                    else if (ch == c'<'):
                        token := LTLT
                        nextChar()
                        if (ch == c'='):
                            token := LTLTEQ
                            nextChar()
                case c'!':
                    token := BANG
                    nextChar()
                    if (ch == c'='):
                        token := BANGEQ
                        nextChar()
                case c'~':
                    token := TILDE
                    nextChar()
                case c'?':
                    token := QMARK
                    nextChar()
                case c':':
                    token := COLONop
                    nextChar()
                case c'@':
                    token := AT
                    nextChar()
                case c'&':
                    token := AMP
                    nextChar()
                    if (ch == c'&'):
                        token := AMPAMP
                        nextChar()
                    else if (ch == c'='):
                        token := AMPEQ
                        nextChar()
                case c'|':
                    token := BAR
                    nextChar()
                    if (ch == c'|'):
                        token := BARBAR
                        nextChar()
                    else if (ch == c'='):
                        token := BAREQ
                        nextChar()
                case c'+':
                    token := PLUS
                    nextChar()
                    if (ch == c'+'):
                        token := PLUSPLUS
                        nextChar()
                    else if (ch == c'='):
                        token := PLUSEQ
                        nextChar()
                case c'-':
                    token := MINUS
                    nextChar()
                    if (ch == c'-'):
                        token := MINUSMINUS
                        nextChar()
                    else if (ch == c'='):
                        token := MINUSEQ
                        nextChar()
                case c'*':
                    token := ASTERISK
                    nextChar()
                    if (ch == c'='):
                        token := ASTERISKEQ
                        nextChar()
                case c'/':
                    nextChar()
                    if (not skipComment()):
                        token := SLASH
                        nextChar()
                        if (ch == c'='):
                            token := SLASHEQ
                            nextChar()
                    else: fetchToken()
                case c'^':
                    token := HAT
                    nextChar()
                    if (ch == c'='):
                        token := HATEQ
                        nextChar()
                case c'%':
                    token := PERCENT
                    nextChar()
                    if (ch == c'='):
                        token := PERCENTEQ
                        nextChar()
                case c'.':
                    token := DOT
                    nextChar()
                    if (c'0' <= ch and ch <= c'9'):
                        putChar(c'.')
                        getFraction()
                    else if (ch == c'.'):
                        nextChar()
                        if (ch == c'.'):
                            nextChar()
                            token := DOTDOTDOT
                        else: error(em"`.` character expected")
                case c';':
                    token := SEMI
                    nextChar()
                case c',':
                    token := COMMA
                    nextChar()
                case c'(':
                    token := LPAREN
                    nextChar()
                case c'{{':
                    token := LBRACE
                    nextChar()
                case c')':
                    token := RPAREN
                    nextChar()
                case c'}}':
                    token := RBRACE
                    nextChar()
                case c'[':
                    token := LBRACKET
                    nextChar()
                case c']':
                    token := RBRACKET
                    nextChar()
                case SU:
                    if (isAtEnd): token := EOF
                    else:
                        error(em"illegal character")
                        nextChar()
                case _:
                    if (Character.isUnicodeIdentifierStart(ch)):
                        putChar(ch)
                        nextChar()
                        getIdentRest()
                    else:
                        error(em"illegal character: {ch.toInt}")
                        nextChar()

        #[protected]# open def skipComment(): Boolean =
            @tailrec def skipLineComment(): Unit =
                match ch:
                case CR | LF | SU: ()
                case _:
                    nextChar()
                    skipLineComment()

            @tailrec def skipJavaComment(): Unit =
                match ch:
                case SU: incompleteInputError(em"unclosed comment")
                case c'*':
                    nextChar()
                    if (ch == c'/'): nextChar() else: skipJavaComment()
                case _:
                    nextChar()
                    skipJavaComment()

            match ch:
            case c'/':
                nextChar()
                skipLineComment()
                True
            case c'*':
                nextChar()
                skipJavaComment()
                True
            case _: False

        # Identifiers ---------------------------------------------------------------

        private def getIdentRest(): Unit =
            while (True):
                match (ch: @switch):
                case c'A' | c'B' | c'C' | c'D' | c'E' | c'F' | c'G' | c'H' | c'I' | c'J' | c'K' | c'L' | c'M' | c'N' | c'O' | c'P' | c'Q' | c'R' | c'S' | c'T' | c'U' | c'V' | c'W' | c'X' | c'Y' | c'Z' | c'$' | c'a' | c'b' | c'c' | c'd' | c'e' | c'f' | c'g' | c'h' | c'i' | c'j' | c'k' | c'l' | c'm' | c'n' | c'o' | c'p' | c'q' | c'r' | c's' | c't' | c'u' | c'v' | c'w' | c'x' | c'y' | c'z' | c'0' | c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9':
                    putChar(ch)
                    nextChar()
                case c'_':
                    putChar(ch)
                    nextChar()
                    getIdentRest()
                    return
                case SU:
                    finishNamed()
                    return
                case _:
                    if (Character.isUnicodeIdentifierPart(ch)):
                        putChar(ch)
                        nextChar()
                    else:
                        finishNamed()
                        return

        # Literals -----------------------------------------------------------------

        #[protected]# open def getlitch(): Unit = getlitch(scanOnly = False, inTextBlock = False)
        """ Read next character in character or string literal."""

        open def getlitch(scanOnly: Boolean, inTextBlock: Boolean): Unit =
            """ Read next character in character or string literal.

                @param scanOnly skip emitting errors or adding to the literal buffer
                @param inTextBlock is this for a text block?
            """
            def octal: Char =
                val leadch: Char = ch
                var oct: Int := digit2int(ch, 8)
                nextChar()
                if (c'0' <= ch and ch <= c'7'):
                    oct := oct * 8 + digit2int(ch, 8)
                    nextChar()
                    if (leadch <= c'3' and c'0' <= ch and ch <= c'7'):
                        oct := oct * 8 + digit2int(ch, 8)
                        nextChar()
                oct.asInstanceOf[Char]
            end octal

            var skip := False

            def greatEscape: Char =
                nextChar()
                if c'0' <= ch and ch <= c'7': octal
                else:
                    x =
                        match ch:
                        case c'b': c'\b'
                        case c's': c' '
                        case c't': c'\t'
                        case c'n': c'\n'
                        case c'f': c'\f'
                        case c'r': c'\r'
                        case c'"': c'"'
                        case c"'": c"'"
                        case c'\\': c'\\'
                        case CR | LF if inTextBlock:
                            if not scanOnly: nextChar()
                            skip := True
                            0
                        case _:
                            if not scanOnly: error("invalid escape character", charOffset - 1)
                            ch

                    if not skip: nextChar()
                    x
            end greatEscape

            # begin getlitch
            val c: Char =
                if ch == c'\\': greatEscape
                else:
                    res = ch
                    nextChar()
                    res

            if not skip and not scanOnly: putChar(c)
        end getlitch

        private def getTextBlock(): Unit =
            """ Read a triple-quote delimited text block, starting after the first three double quotes."""
            # Open delimiter is followed by optional space, then a newline
            while (ch == c' ' or ch == c'\t' or ch == FF): nextChar()
            if (ch != LF and ch != CR):  # CR-LF is already normalized into LF by `JavaCharArrayReader`
                error(em"illegal text block open delimiter sequence, missing line terminator")
                return
            nextChar()
            #[ Do a lookahead scan over the full text block to:
             *   - compute common white space prefix
             *   - find the offset where the text block ends
            ]#
            var commonWhiteSpacePrefix := Int.MaxValue
            var blockEndOffset := 0
            var blockClosed := False
            var lineWhiteSpacePrefix := 0
            var lineIsOnlyWhitespace := True
            val `in` = LookaheadScanner()
            while (not blockClosed and (isUnicodeEscape or ch != SU)):  # Potential end of the block
                if (`in`.ch == c'"'):
                    `in`.nextChar()
                    if (`in`.ch == c'"'):
                        `in`.nextChar()
                        if (`in`.ch == c'"'):
                            blockClosed := True
                            commonWhiteSpacePrefix := commonWhiteSpacePrefix `min` lineWhiteSpacePrefix
                            blockEndOffset := `in`.charOffset - 2
                    # Not the end of the block - just a single or double " character
                    if (not blockClosed): lineIsOnlyWhitespace := False
                else if (`in`.ch == CR or `in`.ch == LF):
                    # new line in the block
                    `in`.nextChar()
                    if (not lineIsOnlyWhitespace):
                        commonWhiteSpacePrefix := commonWhiteSpacePrefix `min` lineWhiteSpacePrefix
                    lineWhiteSpacePrefix := 0
                    lineIsOnlyWhitespace := True
                else if (lineIsOnlyWhitespace and Character.isWhitespace(`in`.ch)):
                    # extend white space prefix
                    `in`.nextChar()
                    lineWhiteSpacePrefix += 1
                else:
                    lineIsOnlyWhitespace := False
                    `in`.getlitch(scanOnly = True, inTextBlock = True)
            # Bail out if the block never did have an end
            if (not blockClosed):
                error(em"unclosed text block")
                return
            # Second pass: construct the literal string value this time
            while (charOffset < blockEndOffset):
                # Drop the line's leading whitespace
                var remainingPrefix := commonWhiteSpacePrefix
                while (remainingPrefix > 0 and ch != CR and ch != LF and charOffset < blockEndOffset):
                    nextChar()
                    remainingPrefix -= 1
                var trailingWhitespaceLength := 0
                var escapedNewline := False  # Does the line end with `\`?
                while (ch != CR and ch != LF and charOffset < blockEndOffset and not escapedNewline):
                    if (Character.isWhitespace(ch)): trailingWhitespaceLength += 1 else: trailingWhitespaceLength := 0
                    # Detect if the line is about to end with `\`
                    if:
                        ch == c'\\' and cond(lookaheadChar()):
                            case CR | LF: True
                    : escapedNewline := True
                    getlitch(scanOnly = False, inTextBlock = True)
                # Remove the last N characters from the buffer */
                def popNChars(n: Int): Unit = litBuf.setLength(litBuf.length() - n)
                # Drop the line's trailing whitespace
                popNChars(trailingWhitespaceLength)
                # Normalize line terminators
                if ((ch == CR or ch == LF) and not escapedNewline):
                    nextChar()
                    putChar(c'\n')
            token := STRINGLIT
            setStrVal()
            # Trailing """
            nextChar()
            nextChar()
            nextChar()
        end getTextBlock

        #[protected]# open def getFraction(): Unit =
            """ read fractional part and exponent of floating point number
               if one is present.
            """
            token := DOUBLELIT
            while (c'0' <= ch and ch <= c'9'):
                putChar(ch)
                nextChar()
            if (ch == c'e' or ch == c'E'):
                lookahead = lookaheadReader()
                lookahead.nextChar()
                if (lookahead.ch == c'+' or lookahead.ch == c'-'): lookahead.nextChar()
                if (c'0' <= lookahead.ch and lookahead.ch <= c'9'):
                    putChar(ch)
                    nextChar()
                    if (ch == c'+' or ch == c'-'):
                        putChar(ch)
                        nextChar()
                    while (c'0' <= ch and ch <= c'9'):
                        putChar(ch)
                        nextChar()
                token := DOUBLELIT
            if (ch == c'd' or ch == c'D'):
                putChar(ch)
                nextChar()
                token := DOUBLELIT
            else if (ch == c'f' or ch == c'F'):
                putChar(ch)
                nextChar()
                token := FLOATLIT
            setStrVal()

        open def intVal(negated: Boolean): Long =
            """ convert name to long value"""
            strVal = self.strVal.nn
            if (token == CHARLIT and not negated): if (strVal.length > 0): strVal.charAt(0).toLong else: 0
            else:
                var value: Long := 0
                divider = if (base == 10): 1 else: 2
                val limit: Long = if (token == LONGLIT): Long.MaxValue else: Int.MaxValue
                var i := 0
                len = strVal.length
                while (i < len):
                    d = digit2int(strVal.charAt(i), base)
                    if (d < 0):
                        error(em"malformed integer number")
                        return 0
                    if (value < 0 or limit / (base / divider) < value or limit - (d / divider) < value * (base / divider) and not (negated and limit == value * base - 1 + d)):
                        error(em"integer number too large")
                        return 0
                    value := value * base + d
                    i += 1
                if (negated): -value else: value

        open def floatVal(negated: Boolean): Double =
            """ convert name, base to double value"""
            val limit: Double = if (token == DOUBLELIT): Double.MaxValue else: Float.MaxValue
            try:
                val value: Double = java.lang.Double.valueOf(strVal.toString).doubleValue()
                if (value > limit): error(em"floating point number too large")
                if (negated): -value else: value
            except NumberFormatException:
                error(em"malformed floating point number")
                0.0

        #[protected]# open def getNumber(): Unit =
            """ read a number into name and set base"""
            while (digit2int(ch, if (base < 10): 10 else: base) >= 0):
                putChar(ch)
                nextChar()
            token := INTLIT
            if (base <= 10 and ch == c'.'):
                lookahead = lookaheadReader()
                lookahead.nextChar()
                match lookahead.ch:
                case c'0' | c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9' | c'd' | c'D' | c'e' | c'E' | c'f' | c'F':
                    putChar(ch)
                    nextChar()
                    return getFraction()
                case _:
                    if (not isIdentifierStart(lookahead.ch)):
                        putChar(ch)
                        nextChar()
                        return getFraction()
            if (base <= 10 and (ch == c'e' or ch == c'E' or ch == c'f' or ch == c'F' or ch == c'd' or ch == c'D')):
                return getFraction()
            setStrVal()
            if (ch == c'l' or ch == c'L'):
                nextChar()
                token := LONGLIT

        # Errors -----------------------------------------------------------------

        override open def toString(): String =
            match token:
            case IDENTIFIER: s"id({name})"
            case CHARLIT: s"char({strVal})"
            case INTLIT: s"int({strVal}, {base})"
            case LONGLIT: s"long({strVal}, {base})"
            case FLOATLIT: s"float({strVal})"
            case DOUBLELIT: s"double({strVal})"
            case STRINGLIT: s"string({strVal})"
            case SEMI: ";"
            case COMMA: ","
            case _: tokenString(token).nn

        #[ Initialization: read first char, then first token ]#
        #[protected]# open def initialize(): Unit =
            nextChar()
            nextToken()

        initialize()

    private val kwMap = buildKeywordMap(keywords)
