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
            case " " | "\t" | CR | LF | FF:
                nextChar()
                fetchToken()
            case _:
                match (ch: @switch):
                case "A" | "B" | "C" | "D" | "E" | "F" | "G" | "H" | "I" | "J" | "K" | "L" | "M" | "N" | "O" | "P" | "Q" | "R" | "S" | "T" | "U" | "V" | "W" | "X" | "Y" | "Z" | "$" | "_" | "a" | "b" | "c" | "d" | "e" | "f" | "g" | "h" | "i" | "j" | "k" | "l" | "m" | "n" | "o" | "p" | "q" | "r" | "s" | "t" | "u" | "v" | "w" | "x" | "y" | "z":
                    putChar(ch)
                    nextChar()
                    getIdentRest()
                case "0":
                    putChar(ch)
                    nextChar()
                    if (ch == "x" or ch == "X"):
                        nextChar()
                        base := 16
                    else: base := 8
                    getNumber()
                case "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9":
                    base := 10
                    getNumber()
                case "\"":
                    nextChar()
                    if ch != "\"":  # "..." non-empty string literal
                        while ch != "\"" and (isUnicodeEscape or ch != CR and ch != LF and ch != SU): getlitch()
                        if ch == "\"":
                            token := STRINGLIT
                            setStrVal()
                            nextChar()
                        else: error(em"unclosed string literal")
                    else:
                        nextChar()
                        if ch != "\"":  # "" empty string literal
                            token := STRINGLIT
                            setStrVal()
                        else:
                            nextChar()
                            getTextBlock()
                case "'":
                    nextChar()
                    getlitch()
                    if (ch == "'"):
                        nextChar()
                        token := CHARLIT
                        setStrVal()
                    else: error(em"unclosed character literal")
                case "=":
                    token := EQUALS
                    nextChar()
                    if (ch == "="):
                        token := EQEQ
                        nextChar()
                case ">":
                    token := GT
                    nextChar()
                    if (ch == "="):
                        token := GTEQ
                        nextChar()
                    else if (ch == ">"):
                        token := GTGT
                        nextChar()
                        if (ch == "="):
                            token := GTGTEQ
                            nextChar()
                        else if (ch == ">"):
                            token := GTGTGT
                            nextChar()
                            if (ch == "="):
                                token := GTGTGTEQ
                                nextChar()
                case "<":
                    token := LT
                    nextChar()
                    if (ch == "="):
                        token := LTEQ
                        nextChar()
                    else if (ch == "<"):
                        token := LTLT
                        nextChar()
                        if (ch == "="):
                            token := LTLTEQ
                            nextChar()
                case "!":
                    token := BANG
                    nextChar()
                    if (ch == "="):
                        token := BANGEQ
                        nextChar()
                case "~":
                    token := TILDE
                    nextChar()
                case "?":
                    token := QMARK
                    nextChar()
                case ":":
                    token := COLONop
                    nextChar()
                case "@":
                    token := AT
                    nextChar()
                case "&":
                    token := AMP
                    nextChar()
                    if (ch == "&"):
                        token := AMPAMP
                        nextChar()
                    else if (ch == "="):
                        token := AMPEQ
                        nextChar()
                case "|":
                    token := BAR
                    nextChar()
                    if (ch == "|"):
                        token := BARBAR
                        nextChar()
                    else if (ch == "="):
                        token := BAREQ
                        nextChar()
                case "+":
                    token := PLUS
                    nextChar()
                    if (ch == "+"):
                        token := PLUSPLUS
                        nextChar()
                    else if (ch == "="):
                        token := PLUSEQ
                        nextChar()
                case "-":
                    token := MINUS
                    nextChar()
                    if (ch == "-"):
                        token := MINUSMINUS
                        nextChar()
                    else if (ch == "="):
                        token := MINUSEQ
                        nextChar()
                case "*":
                    token := ASTERISK
                    nextChar()
                    if (ch == "="):
                        token := ASTERISKEQ
                        nextChar()
                case "/":
                    nextChar()
                    if (not skipComment()):
                        token := SLASH
                        nextChar()
                        if (ch == "="):
                            token := SLASHEQ
                            nextChar()
                    else: fetchToken()
                case "^":
                    token := HAT
                    nextChar()
                    if (ch == "="):
                        token := HATEQ
                        nextChar()
                case "%":
                    token := PERCENT
                    nextChar()
                    if (ch == "="):
                        token := PERCENTEQ
                        nextChar()
                case ".":
                    token := DOT
                    nextChar()
                    if ("0" <= ch and ch <= "9"):
                        putChar(".")
                        getFraction()
                    else if (ch == "."):
                        nextChar()
                        if (ch == "."):
                            nextChar()
                            token := DOTDOTDOT
                        else: error(em"`.` character expected")
                case ";":
                    token := SEMI
                    nextChar()
                case ",":
                    token := COMMA
                    nextChar()
                case "(":
                    token := LPAREN
                    nextChar()
                case "{":
                    token := LBRACE
                    nextChar()
                case ")":
                    token := RPAREN
                    nextChar()
                case "}":
                    token := RBRACE
                    nextChar()
                case "[":
                    token := LBRACKET
                    nextChar()
                case "]":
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
                case "*":
                    nextChar()
                    if (ch == "/"): nextChar() else: skipJavaComment()
                case _:
                    nextChar()
                    skipJavaComment()

            match ch:
            case "/":
                nextChar()
                skipLineComment()
                True
            case "*":
                nextChar()
                skipJavaComment()
                True
            case _: False

        # Identifiers ---------------------------------------------------------------

        private def getIdentRest(): Unit =
            while (True):
                match (ch: @switch):
                case "A" | "B" | "C" | "D" | "E" | "F" | "G" | "H" | "I" | "J" | "K" | "L" | "M" | "N" | "O" | "P" | "Q" | "R" | "S" | "T" | "U" | "V" | "W" | "X" | "Y" | "Z" | "$" | "a" | "b" | "c" | "d" | "e" | "f" | "g" | "h" | "i" | "j" | "k" | "l" | "m" | "n" | "o" | "p" | "q" | "r" | "s" | "t" | "u" | "v" | "w" | "x" | "y" | "z" | "0" | "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9":
                    putChar(ch)
                    nextChar()
                case "_":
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
                if ("0" <= ch and ch <= "7"):
                    oct := oct * 8 + digit2int(ch, 8)
                    nextChar()
                    if (leadch <= "3" and "0" <= ch and ch <= "7"):
                        oct := oct * 8 + digit2int(ch, 8)
                        nextChar()
                oct.asInstanceOf[Char]
            end octal

            var skip := False

            def greatEscape: Char =
                nextChar()
                if "0" <= ch and ch <= "7": octal
                else:
                    x =
                        match ch:
                        case "b": "\b"
                        case "s": " "
                        case "t": "\t"
                        case "n": "\n"
                        case "f": "\f"
                        case "r": "\r"
                        case "\"": "\""
                        case "'": "'"
                        case "\\": "\\"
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
                if ch == "\\": greatEscape
                else:
                    res = ch
                    nextChar()
                    res

            if not skip and not scanOnly: putChar(c)
        end getlitch

        private def getTextBlock(): Unit =
            """ Read a triple-quote delimited text block, starting after the first three double quotes."""
            # Open delimiter is followed by optional space, then a newline
            while (ch == " " or ch == "\t" or ch == FF): nextChar()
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
                if (`in`.ch == "\""):
                    `in`.nextChar()
                    if (`in`.ch == "\""):
                        `in`.nextChar()
                        if (`in`.ch == "\""):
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
                        ch == "\\" and cond(lookaheadChar()):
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
                    putChar("\n")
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
            while ("0" <= ch and ch <= "9"):
                putChar(ch)
                nextChar()
            if (ch == "e" or ch == "E"):
                lookahead = lookaheadReader()
                lookahead.nextChar()
                if (lookahead.ch == "+" or lookahead.ch == "-"): lookahead.nextChar()
                if ("0" <= lookahead.ch and lookahead.ch <= "9"):
                    putChar(ch)
                    nextChar()
                    if (ch == "+" or ch == "-"):
                        putChar(ch)
                        nextChar()
                    while ("0" <= ch and ch <= "9"):
                        putChar(ch)
                        nextChar()
                token := DOUBLELIT
            if (ch == "d" or ch == "D"):
                putChar(ch)
                nextChar()
                token := DOUBLELIT
            else if (ch == "f" or ch == "F"):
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
            if (base <= 10 and ch == "."):
                lookahead = lookaheadReader()
                lookahead.nextChar()
                match lookahead.ch:
                case "0" | "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9" | "d" | "D" | "e" | "E" | "f" | "F":
                    putChar(ch)
                    nextChar()
                    return getFraction()
                case _:
                    if (not isIdentifierStart(lookahead.ch)):
                        putChar(ch)
                        nextChar()
                        return getFraction()
            if (base <= 10 and (ch == "e" or ch == "E" or ch == "f" or ch == "F" or ch == "d" or ch == "D")):
                return getFraction()
            setStrVal()
            if (ch == "l" or ch == "L"):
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
