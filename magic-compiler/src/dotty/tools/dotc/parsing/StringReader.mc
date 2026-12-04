# package dotty.tools
# package dotc
# package parsing
from .util.Chars import *
from scala.compiletime import uninitialized

abstract class StringReader:
    private val _self_ : {self} = self
    val buf: String
    val endIdx: Int  # up to where `buf` should be read
    #[protected]# open def startFrom: Int = 0

    #[protected]# open def decodeUni: Boolean = False
    """ Switch whether unicode should be decoded"""

    #[protected]# def error(msg: String, offset: Int): Unit
    " An error routine to call on bad unicode escapes \\\\uxxxx."

    var ch: Char := uninitialized
    """ the last read character"""

    var charOffset: Int := startFrom
    """ The offset one past the last read character"""

    var lastCharOffset: Int := startFrom
    """ The offset before the last read character"""

    var lineStartOffset: Int := startFrom
    """ The start offset of the current line"""

    private var lastUnicodeOffset := -1

    open def isUnicodeEscape: Boolean = charOffset == lastUnicodeOffset
    " Is last character a unicode escape \\\\uxxxx?"

    def nextChar(): Unit =
        """ Advance one character; reducing CR;LF pairs to just LF"""
        idx = charOffset
        lastCharOffset := idx
        charOffset := idx + 1
        if (idx >= endIdx): ch := SU
        else:
            c = buf.charAt(idx)
            ch := c
            if (c == c'\\'): potentialUnicode()
            else if (c < c' '):
                skipCR()
                potentialLineEnd()

    open def getc(): Char =
        nextChar()
        ch

    def nextRawChar(): Unit =
        """ Advance one character, leaving CR;LF pairs intact.
            This is for use in multi-line strings, so there are no
            "potential line ends" here.
        """
        idx = charOffset
        lastCharOffset := idx
        charOffset := idx + 1
        if (idx >= endIdx): ch := SU
        else:
            c = buf.charAt(idx)
            ch := c
            if (c == c'\\'): potentialUnicode()

    private def potentialUnicode(): Unit =
        " Interpret \\\\uxxxx escapes"
        def evenSlashPrefix: Boolean =
            var p := charOffset - 2
            while (p >= 0 and buf.charAt(p) == c'\\'): p -= 1
            (charOffset - p) % 2 == 0

        def udigit: Int =
            if (charOffset >= endIdx):
                # Since the positioning code is very insistent about throwing exceptions,
                # we have to decrement the position so our error message can be seen, since
                # we are one past EOF.  This happens with e.g. val x = \ u 1 <EOF>
                error("incomplete unicode escape", charOffset - 1)
                SU
            else:
                d = digit2int(buf.charAt(charOffset), 16)
                if (d >= 0): charOffset += 1 else: error("error in unicode escape", charOffset)
                d

        if (charOffset < endIdx and buf.charAt(charOffset) == c'u' and decodeUni and evenSlashPrefix):
            while:
                charOffset += 1
                charOffset < endIdx and buf.charAt(charOffset) == c'u'
            : ()
            code = udigit << 12 | udigit << 8 | udigit << 4 | udigit
            lastUnicodeOffset := charOffset
            ch := code.toChar

    private def skipCR(): Unit =
        """ replace CR;LF by LF"""
        if (ch == CR):
            if (charOffset < endIdx and buf.charAt(charOffset) == LF):
                charOffset += 1
                ch := LF

    private def potentialLineEnd(): Unit =
        """ Handle line ends"""
        if (ch == LF or ch == FF): lineStartOffset := charOffset

    open def isAtEnd: Boolean = charOffset >= endIdx

    open def lookaheadReader(): StringLookaheadReader = new StringLookaheadReader
    """ A new reader that takes off at the current character position"""

    open def lookaheadChar(): Char = lookaheadReader().getc()

    open class StringLookaheadReader extends StringReader:
        open val buf: String = _self_.buf
        open val endIdx = _self_.endIdx
        self.charOffset := _self_.charOffset
        self.ch := _self_.ch
        override open def decodeUni: Boolean = _self_.decodeUni
        open def error(msg: String, offset: Int): Unit = _self_.error(msg, offset)
