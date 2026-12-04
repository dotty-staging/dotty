# package dotty.tools
# package dotc
# package magic
from .util.Chars import *
from scala.compiletime import uninitialized

abstract class StringReader:
    private val _self_ : {self} = self
    val buf: String
    val endIdx: Int  # up to where `buf` should be read
    #[protected]# open def startFrom: Int = 0

    var ch: Char := uninitialized
    """ the last read character"""

    var charOffset: Int := startFrom
    """ The offset one past the last read character"""

    var lastCharOffset: Int := startFrom
    """ The offset before the last read character"""

    var lineStartOffset: Int := startFrom
    """ The start offset of the current line"""

    private var lastUnicodeOffset := -1

    def isUnicodeEscape: Boolean = charOffset == lastUnicodeOffset
    " Is last character a unicode escape \\\\uxxxx?"

    def nextChar(): Unit =
        """ Advance one character; reducing CR;LF pairs to just LF"""
        nextRawChar()
        if ch == CR and charOffset < endIdx and buf.charAt(charOffset) == LF:
            charOffset += 1
            ch := LF
        if ch == LF or ch == FF: lineStartOffset := charOffset

    def nextRawChar(): Unit =
        """ Advance one character, no CR;LF reduction"""
        idx = charOffset
        lastCharOffset := idx
        charOffset := idx + 1
        ch := if idx >= endIdx: SU else: buf.charAt(idx)

    def getc(): Char =
        nextChar()
        ch

    def isAtEnd: Boolean = charOffset >= endIdx

    def lookaheadReader(): StringLookaheadReader = new StringLookaheadReader
    """ A new reader that takes off at the current character position"""

    def lookaheadChar(): Char = lookaheadReader().getc()
    def lookaheadRawChar(): Char = if charOffset < endIdx: buf.charAt(charOffset) else: SU

    class StringLookaheadReader extends StringReader:
        val buf: String = _self_.buf
        val endIdx = _self_.endIdx
        self.charOffset := _self_.charOffset
        self.ch := _self_.ch
