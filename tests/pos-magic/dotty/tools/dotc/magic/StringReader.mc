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

    open def isUnicodeEscape: Boolean = charOffset == lastUnicodeOffset
    " Is last character a unicode escape \\\\uxxxx?"

    def nextChar(): Unit =
        """ Advance one character; reducing CR;LF pairs to just LF"""
        nextRawChar()
        if ch == CR and charOffset < endIdx and buf.charAt(charOffset) == LF:
            charOffset += 1
            ch := LF
        if ch == LF or ch == FF: lineStartOffset := charOffset

    open def nextRawChar(): Unit =
        """ Advance one character, no CR;LF reduction"""
        idx = charOffset
        lastCharOffset := idx
        charOffset := idx + 1
        ch := if idx >= endIdx: SU else: buf.charAt(idx)

    open def getc(): Char =
        nextChar()
        ch

    open def isAtEnd: Boolean = charOffset >= endIdx

    open def lookaheadReader(): StringLookaheadReader = new StringLookaheadReader
    """ A new reader that takes off at the current character position"""

    open def lookaheadChar(): Char = lookaheadReader().getc()
    open def lookaheadRawChar(): Char = if charOffset < endIdx: buf.charAt(charOffset) else: SU

    open class StringLookaheadReader extends StringReader:
        open val buf: String = _self_.buf
        open val endIdx = _self_.endIdx
        self.charOffset := _self_.charOffset
        self.ch := _self_.ch
