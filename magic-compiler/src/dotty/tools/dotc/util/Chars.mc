# package dotty.tools.dotc.util
from scala.annotation import switch
from .Character import LETTER_NUMBER, LOWERCASE_LETTER, OTHER_LETTER, TITLECASE_LETTER, UPPERCASE_LETTER
from .Character import MATH_SYMBOL, OTHER_SYMBOL
from .Character import isISOControl as isControl, isJavaIdentifierPart, isUnicodeIdentifierStart, isUnicodeIdentifierPart
from java.lang import StringBuilder

object Chars:
    """ Contains constants and classifier methods for characters"""
    inline val LF = c'\n'
    inline val FF = c'\f'
    inline val CR = c'\r'
    inline val SU = c'\u001a'
    type CodePoint = Int

    def digit2int(ch: Char, base: Int): Int =
        """ Convert a character digit to an Int according to given base,
            -1 if no success
        """
        num =
            if (ch <= c'9'): ch - c'0'
            else if (c'a' <= ch and ch <= c'z'): ch - c'a' + 10
            else if (c'A' <= ch and ch <= c'Z'): ch - c'A' + 10
            else: -1

        if (0 <= num and num < base): num else: -1

    private val char2uescapeArray = Array[Char](c'\\', c'u', 0, 0, 0, 0)
    " Buffer for creating '\\ u XXXX' strings."

    def char2uescape(c: Char): String =
        """ Convert a character to a backslash-u escape"""
        inline def hexChar(ch: Int): Char = ((if (ch < 10): c'0' else: c'A' - 10) + ch).toChar
        char2uescapeArray(2) := hexChar((c >> 12))
        char2uescapeArray(3) := hexChar((c >> 8) % 16)
        char2uescapeArray(4) := hexChar((c >> 4) % 16)
        char2uescapeArray(5) := hexChar((c) % 16)
        new String(char2uescapeArray)

    def isLineBreakChar(c: Char): Boolean =
        """ Is character a line break?"""
        match (c: @switch):
        case LF | FF | CR | SU: True
        case _: False

    inline def isWhitespace(c: Char): Boolean =
        """ Is character a whitespace character (but not a new line)?"""
        c == c' ' or c == c'\t' or c == CR

    def isVarPart(c: Char): Boolean =
        " Can character form part of a doc comment variable \\$xxx?"
        c'0' <= c and c <= c'9' or c'A' <= c and c <= c'Z' or c'a' <= c and c <= c'z'

    def isIdentifierStart(c: Char): Boolean = (c == c'_') or (c == c'$') or isUnicodeIdentifierStart(c)
    """ Can character start an alphanumeric Scala identifier?"""

    def isIdentifierStart(c: CodePoint): Boolean =
        (c == c'_') or (c == c'$') or isUnicodeIdentifierStart(c)

    def isIdentifierPart(c: Char): Boolean = (c == c'$') or isUnicodeIdentifierPart(c)
    """ Can character form part of an alphanumeric Scala identifier?"""

    def isIdentifierPart(c: CodePoint) = (c == c'$') or isUnicodeIdentifierPart(c)

    def isSpecial(c: Char): Boolean =
        """ Is character a math or other symbol in Unicode?"""
        chtp = Character.getType(c)
        chtp == MATH_SYMBOL.toInt or chtp == OTHER_SYMBOL.toInt

    def isSpecial(codePoint: CodePoint) =
        chtp = Character.getType(codePoint)
        chtp == MATH_SYMBOL.toInt or chtp == OTHER_SYMBOL.toInt

    def isValidJVMChar(c: Char): Boolean = not (c == c'.' or c == c';' or c == c'[' or c == c'/')

    def isValidJVMMethodChar(c: Char): Boolean =
        not (c == c'.' or c == c';' or c == c'[' or c == c'/' or c == c'<' or c == c'>')

    def isScalaLetter(c: Char): Boolean =
        match Character.getType(c: @switch):
        case LOWERCASE_LETTER | UPPERCASE_LETTER | OTHER_LETTER | TITLECASE_LETTER | LETTER_NUMBER: True
        case _: c == c'$' or c == c'_'

    def isScalaLetter(c: CodePoint): Boolean =
        match Character.getType(c: @switch):
        case LOWERCASE_LETTER | UPPERCASE_LETTER | OTHER_LETTER | TITLECASE_LETTER | LETTER_NUMBER: True
        case _: c == c'$' or c == c'_'

    def isOperatorPart(c: Char): Boolean =
        """ Can character form part of a Scala operator name?"""
        match (c: @switch):
        case c'~' | c'!' | c'@' | c'#' | c'%' | c'^' | c'*' | c'+' | c'-' | c'<' | c'>' | c'?' | c':' | c'=' | c'&' | c'|' | c'/' | c'\\':
            True
        case c: isSpecial(c)

    def isOperatorPart(c: CodePoint): Boolean =
        match (c: @switch):
        case c'~' | c'!' | c'@' | c'#' | c'%' | c'^' | c'*' | c'+' | c'-' | c'<' | c'>' | c'?' | c':' | c'=' | c'&' | c'|' | c'/' | c'\\':
            True
        case c: isSpecial(c)

    def willBeEncoded(c: Char): Boolean = not isJavaIdentifierPart(c)
    """ Would the character be encoded by `NameTransformer.encode`?"""

    private inline def requiresFormat(c: Char): Boolean =
        match (c: @switch):
        case c'\b' | c'\t' | c'\n' | c'\f' | c'\r' | c'"' | c"'" | c'\\': True
        case c: isControl(c)

    def escapedString(text: String, quoted: Boolean): String =
        inline def doBuild: String =
            b = StringBuilder(text.length + 16)
            if quoted: b.append(c'"')
            var i := 0
            while i < text.length:
                escapedChar(b, text.charAt(i))
                i += 1
            if quoted: b.append(c'"')
            b.toString

        var i := 0
        while i < text.length:
            if requiresFormat(text.charAt(i)): return doBuild
            i += 1
        if quoted: "\"" + text + "\"" else: text

    def escapedChar(ch: Char): String =
        if requiresFormat(ch):
            b = StringBuilder().append(c"'")
            escapedChar(b, ch)
            b.append(c"'").toString
        else: "'" + ch + "'"

    private def escapedChar(b: StringBuilder, c: Char): Unit =
        inline def quadNibble(x: Int, i: Int): Unit =
            if i < 4:
                quadNibble(x >> 4, i + 1)
                n = x & 0xF
                c = if (n < 10): c'0' + n else: c'a' + (n - 10)
                b.append(c.toChar)

        replace =
            match (c: @switch):
            case c'\b': "\\b"
            case c'\t': "\\t"
            case c'\n': "\\n"
            case c'\f': "\\f"
            case c'\r': "\\r"
            case c'"': "\\\""
            case c"'": "\\'"
            case c'\\': "\\\\"
            case c:
                if isControl(c):
                    b.append("\\u")
                    quadNibble(c.toInt, 0)
                else: b.append(c)
                return

        b.append(replace)
