# package dotty.tools.dotc
# package parsing
# package xml
from scala.collection import mutable

object Utility:
    """The `Utility` object provides utility functions for processing instances
       of bound and not bound XML classes, as well as escaping text nodes.

       @author Burak Emir
    """
    from .util.Chars import SU

    private val unescMap =
        Map(("lt", c'<'), ("gt", c'>'), ("amp", c'&'), ("quot", c'"'), ("apos", c"'"))

    private def unescape(ref: String, s: StringBuilder): StringBuilder | Null =
        """Appends unescaped string to `s`, `amp` becomes `&amp;`,
           `lt` becomes `&lt;` etc..

           @return    `'''null'''` if `ref` was not a predefined entity.
        """
        ((unescMap `get` ref) `map` (s `append` _)).orNull

    def parseAttributeValue[T](value: String, text: String => T, entityRef: String => T): List[T] =
        sb = new StringBuilder
        var rfb: StringBuilder | Null := None
        nb = new mutable.ListBuffer[T]
        it = value.iterator
        while (it.hasNext):
            var c := it.next()
            # entity! flush buffer into text node
            if (c == c'&'):
                c := it.next()
                if (c == c'#'):
                    c := it.next()

                    theChar =
                        parseCharRef(
                            () => c,
                            () => c := it.next(),
                            s => raise new RuntimeException(s),
                            s => raise new RuntimeException(s)
                        )

                    sb.append(theChar)
                else:
                    if (rfb `eq` None): rfb := new StringBuilder
                    rfb `append` c
                    c := it.next()
                    while (c != c';'):
                        rfb.append(c)
                        c := it.next()
                    ref = rfb.toString()
                    rfb.clear()
                    match unescape(ref, sb):
                    case None:
                        if (not sb.isEmpty):  # flush buffer
                            nb += text(sb.toString())
                            sb.clear()
                        nb += entityRef(ref)  # add entityref
                    case _: ()
            else: sb `append` c
        if (not sb.isEmpty): #[ flush buffer ]# nb += text(sb.toString())
        nb.toList

    def parseCharRef(ch: () => Char, nextch: () => Unit, reportSyntaxError: String => Unit, reportTruncatedError: String => Unit): String =
        """{{{
             CharRef ::= "&amp;#" '0'..'9' {'0'..'9'} ";"
                       | "&amp;#x" '0'..'9'|'A'..'F'|'a'..'f' { hexdigit } ";"
           }}}
           See [66]
        """
        hex = ch() == c'x'
        if (hex): nextch()
        base = if (hex): 16 else: 10
        var i := 0
        while (ch() != c';'):
            match ch():
            case c'0' | c'1' | c'2' | c'3' | c'4' | c'5' | c'6' | c'7' | c'8' | c'9':
                i := i * base + ch().asDigit
            case c'a' | c'b' | c'c' | c'd' | c'e' | c'f' | c'A' | c'B' | c'C' | c'D' | c'E' | c'F':
                if (not hex):
                    reportSyntaxError("hex char not allowed in decimal char ref\n" + "Did you mean to write &#x ?")
                else: i := i * base + ch().asDigit
            case SU: reportTruncatedError("")
            case _: reportSyntaxError("character '" + ch() + "' not allowed in char ref\n")
            nextch()
        new String(Array(i), 0, 1)

    def isSpace(ch: Char): Boolean =
        """ {{{
            (#x20 | #x9 | #xD | #xA)
            }}}
        """
        match ch:
        case c'\t' | c'\n' | c'\r' | c' ': True
        case _: False

    def isSpace(cs: Seq[Char]): Boolean = cs.nonEmpty and (cs `forall` isSpace)
    """ {{{
        (#x20 | #x9 | #xD | #xA)+
        }}}
    """

    def isNameChar(ch: Char): Boolean =
        """ {{{
            NameChar ::= Letter | Digit | '.' | '-' | '_' | ':'
                       | CombiningChar | Extender
            }}}
            See [4] and Appendix B of XML 1.0 specification.
        """
        from java.lang.Character import *
        # The constants represent groups Mc, Me, Mn, Lm, and Nd.

        isNameStart(ch) or:
            match getType(ch).toByte:
            case COMBINING_SPACING_MARK | ENCLOSING_MARK | NON_SPACING_MARK | MODIFIER_LETTER | DECIMAL_DIGIT_NUMBER:
                True
            case _: ".-:" `contains` ch

    def isNameStart(ch: Char): Boolean =
        """ {{{
            NameStart ::= ( Letter | '_' )
            }}}
            where Letter means in one of the Unicode general
            categories `{ Ll, Lu, Lo, Lt, Nl }`.

            We do not allow a name to start with `:`.
            See [3] and Appendix B of XML 1.0 specification
        """
        from java.lang.Character import *
        match getType(ch).toByte:
        case LOWERCASE_LETTER | UPPERCASE_LETTER | OTHER_LETTER | TITLECASE_LETTER | LETTER_NUMBER: True
        case _: ch == c'_'

    def isName(s: String): Boolean =
        """ {{{
            Name ::= ( Letter | '_' ) (NameChar)*
            }}}
            See [5] of XML 1.0 specification.
        """
        s.nonEmpty and isNameStart(s.head) and (s.tail `forall` isNameChar)
