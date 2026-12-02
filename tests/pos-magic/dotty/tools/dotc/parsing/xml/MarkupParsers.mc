# package dotty.tools
# package dotc
# package parsing
# package xml
from scala.compiletime import uninitialized
from scala.collection import mutable
from scala.collection import BufferedIterator
from .core.Contexts import Context
from .mutable import Buffer, ArrayBuffer, ListBuffer
from scala.util.control import ControlThrowable
from .util.Chars import SU
from .Parsers import *
from .util.Spans import *
from .core import *
from .Constants import *
from .Decorators import em, toMessage
from .util import SourceFile
from .Utility import *

# XXX/Note: many/most of the functions in here are almost direct cut and pastes
# from another file - scala.xml.parsing.MarkupParser, it looks like.
# (It was like that when I got here.) They used to be commented "[Duplicate]" butx
# since approximately all of them were, I snipped it as noise.  As far as I can
# tell this wasn't for any particularly good reason, but slightly different
# compiler and library parser interfaces meant it would take some setup.
#
# I rewrote most of these, but not as yet the library versions: so if you are
# tempted to touch any of these, please be aware of that situation and try not
# to let it get any worse.  -- paulp

object MarkupParsers:
    """ This trait ...

        @author  Burak Emir
        @version 1.0
    """
    from .ast.untpd import *

    case object MissingEndTagControl extends ControlThrowable:
        override def getMessage: String = "start tag was here: "

    case object ConfusedAboutBracesControl extends ControlThrowable:
        override def getMessage: String =
            " I encountered a '}' where I didn't expect one, maybe this tag isn't closed <"

    case object TruncatedXMLControl extends ControlThrowable:
        override def getMessage: String = "input ended while parsing XML"

    open class MarkupParser(parser: Parser, val preserveWS: Boolean)(using Context) extends MarkupParserCommon:
        from .Tokens import LBRACE, RBRACE
        type PositionType = Span
        type InputType = StringReader
        type ElementType = Tree
        type AttributesType = mutable.Map[String, Tree]
        type NamespaceType = Any  # namespaces ignored
        open def mkAttributes(name: String, other: NamespaceType): AttributesType = xAttributes
        open def eof: Boolean = False
        open def truncatedError(msg: String): Nothing = raise TruncatedXMLControl

        open def xHandleError(that: Char, msg: String): Unit =
            if (ch == SU): raise TruncatedXMLControl else: reportSyntaxError(msg)

        var input: StringReader := uninitialized
        open def lookahead(): BufferedIterator[Char] = (input.buf `drop` input.charOffset).iterator.buffered
        from .parser import symbXMLBuilder as handle
        open def curOffset: Int = input.lastCharOffset
        var tmppos: Span := NoSpan
        open def ch: Char = input.ch

        open def nextch(): Unit = input.nextChar()
        """ this method assign the next character to ch and advances in input"""

        #[protected]# open def ch_returning_nextch: Char =
            result = ch
            input.nextChar()
            result

        open def mkProcInstr(position: Span, name: String, text: String): ElementType =
            parser.symbXMLBuilder.procInstr(position, name, text)

        var xEmbeddedBlock: Boolean := False
        private var debugLastStartElement := List.empty[(Int, String)]
        private def debugLastPos = debugLastStartElement.head._1
        private def debugLastElem = debugLastStartElement.head._2

        private def errorBraces() =
            reportSyntaxError("in XML content, please use '}}' to express '}'")
            raise ConfusedAboutBracesControl

        open def errorNoEnd(tag: String): Nothing =
            reportSyntaxError("expected closing tag of " + tag)
            raise MissingEndTagControl

        open def xCheckEmbeddedBlock: Boolean =
            """ checks whether next character starts a Scala block, if yes, skip it.
               @return true if next character starts a scala block
            """
            # attentions, side-effect, used in xText
            xEmbeddedBlock :=
                (ch == c'{{') and:
                    nextch()
                    (ch != c'{{')
            xEmbeddedBlock

        open def xAttributes: mutable.LinkedHashMap[String, Tree] =
            """ parse attribute and add it to listmap
                [41] Attributes   ::= { S Name Eq AttValue }
                     AttValue     ::= `'` { _  } `'`
                                    | `"` { _ } `"`
                                    | `{` scalablock `}`
            """
            aMap = mutable.LinkedHashMap[String, Tree]()
            while (isNameStart(ch)):
                start = curOffset
                key = xName
                xEQ()
                delim = ch
                mid = curOffset

                val value: Tree =
                    match ch:
                    case c'"' | c"'":
                        tmp = xAttributeValue(ch_returning_nextch)
                        try: handle.parseAttribute(Span(start, curOffset, mid), tmp)
                        except RuntimeException as e:
                            errorAndResult("error parsing attribute value", parser.errorTermTree(parser.`in`.offset))
                    case c'{{':
                        nextch()
                        xEmbeddedExpr
                    case SU: raise TruncatedXMLControl
                    case _:
                        errorAndResult(
                            "' or \" delimited attribute value or '{' scala-expr '}' expected",
                            Literal(Constant("<syntax-error>"))
                        )

                # well-formedness constraint: unique attribute names
                if (aMap `contains` key): reportSyntaxError("attribute %s may only be defined once" `format` key)
                aMap(key) := value
                if (ch != c'/' and ch != c'>'): xSpace()
            aMap

        open def xCharData: Tree =
            """ '<! CharData ::= [CDATA[ ( {char} - {char}"]]>"{char} ) ']]>'

               see [15]
            """
            start = curOffset
            xToken("[CDATA[")
            mid = curOffset
            xTakeUntil(handle.charData, () => Span(start, curOffset, mid), "]]>")

        open def xUnparsed(start: Int): Tree =
            xTakeUntil(handle.unparsed, () => Span(start, curOffset, start), "</xml:unparsed>")

        open def xComment: Tree =
            """ Comment ::= '<!--' ((Char - '-') | ('-' (Char - '-')))* '-->'

               see [15]
            """
            start = curOffset - 2  # Rewinding to include "<!"
            xToken("--")
            xTakeUntil(handle.comment, () => Span(start, curOffset, start), "-->")

        open def appendText(span: Span, ts: Buffer[Tree], txt: String): Unit =
            def append(t: String) = ts `append` handle.text(span, t)
            if (preserveWS): append(txt)
            else:
                sb = new StringBuilder
                txt `foreach` local:
                    c =>
                        if (not isSpace(c)): sb `append` c
                        else if (sb.isEmpty or not isSpace(sb.last)): sb `append` c' '
                trimmed = sb.toString.trim
                if (not trimmed.isEmpty): append(trimmed)

        open def content_AMP(ts: ArrayBuffer[Tree]): Unit =
            """ adds entity/character to ts as side-effect
                @precond ch == '&'
            """
            nextch()

            toAppend =
                match ch:
                case c'#':  # CharacterRef
                    nextch()
                    theChar = handle.text(tmppos, xCharRef)
                    xToken(c';')
                    theChar
                case _:  # EntityRef
                    n = xName
                    xToken(c';')
                    handle.entityRef(tmppos, n)

            ts `append` toAppend

        open def content_BRACE(p: Span, ts: ArrayBuffer[Tree]): Unit =
            """ @precond ch == '{'
                @postcond: xEmbeddedBlock == false!
            """
            if (xCheckEmbeddedBlock): ts `append` xEmbeddedExpr else: appendText(p, ts, xText)

        private def content_LT(ts: ArrayBuffer[Tree]): Boolean =
            """ Returns true if it encounters an end tag (without consuming it),
                appends trees to ts as side-effect.

                @param ts ...
                @return   ...
            """
            if (ch == c'/'): return True  # end tag

            toAppend =
                match ch:
                case c'!':
                    nextch()
                    if (ch == c'['): xCharData else: xComment  # CDATA or Comment
                case c'?':
                    nextch()
                    xProcInstr  # PI
                case _: element  # child node

            ts `append` toAppend
            False

        open def content: Buffer[Tree] =
            ts = new ArrayBuffer[Tree]
            while (True):
                if (xEmbeddedBlock): ts `append` xEmbeddedExpr
                else:
                    tmppos := Span(curOffset)
                    match ch:
                    # end tag, cdata, comment, pi or child node
                    case c'<':
                        nextch()
                        if (content_LT(ts)): return ts
                    # either the character '{' or an embedded scala block }
                    case c'{{': content_BRACE(tmppos, ts)  # }
                    # EntityRef or CharRef
                    case c'&': content_AMP(ts)
                    case SU: return ts
                    # text content - here xEmbeddedBlock might be true
                    case _: appendText(tmppos, ts, xText)
            unreachable

        open def element: Tree =
            """ '<' element ::= xmlTag1 '>'  { xmlExpr | '{' simpleExpr '}' } ETag
                              | xmlTag1 '/' '>'
            """
            start = curOffset - 1  # include <
            val (qname, attrMap) = xTag(())
            if (ch == c'/'):  # empty element
                xToken("/>")
                handle.element(Span(start, curOffset, start), qname, attrMap, True, new ListBuffer[Tree])
            else:
                # handle content
                xToken(c'>')
                if (qname == "xml:unparsed"): return xUnparsed(start)
                debugLastStartElement := (start, qname) :: debugLastStartElement
                ts = content
                xEndTag(qname)
                debugLastStartElement := debugLastStartElement.tail
                span = Span(start, curOffset, start)
                match qname:
                case "xml:group": handle.group(span, ts)
                case _: handle.element(span, qname, attrMap, False, ts)

        private def xText: String =
            """ parse character data.
                precondition: xEmbeddedBlock == false (we are not in a scala block)
            """
            assert(not xEmbeddedBlock, "internal error: encountered embedded block")
            buf = new StringBuilder
            def done = buf.toString
            while (ch != SU):
                if (ch == c'}}'): if (charComingAfter(nextch()) == c'}}'): nextch() else: errorBraces()
                buf `append` ch
                nextch()
                if (xCheckEmbeddedBlock or ch == c'<' or ch == c'&'): return done
            done

        inline private def xLiteralCommon(f: () => Tree, ifTruncated: String => Unit): Tree =
            """ Some try/catch/finally logic used by xLiteral and xLiteralPattern."""
            assert(parser.`in`.token == Tokens.XMLSTART)
            saved = parser.`in`.newTokenData
            saved.copyFrom(parser.`in`)
            var output: Tree := None.asInstanceOf[Tree]
            try: output := f()
            except Throwable as _ex_ :
                match _ex_ :
                case TruncatedXMLControl as c: ifTruncated(c.getMessage)
                case (MissingEndTagControl | ConfusedAboutBracesControl) as c:
                    parser.syntaxError(em"{c.getMessage}{debugLastElem}>", debugLastPos)
                case (_: ArrayIndexOutOfBoundsException):
                    parser.syntaxError(em"missing end tag in XML literal for <{debugLastElem}>", debugLastPos)
                case _: raise
            finally: parser.`in`.resume(saved)
            if (output == None): parser.errorTermTree(parser.`in`.offset) else: output

        private def charComingAfter(body: => Unit): Char =
            """ Use a lookahead parser to run speculative body, and return the first char afterward."""
            try:
                input := input.lookaheadReader()
                body
                ch
            finally: input := parser.`in`

        open def xLiteral: Tree =
            """ xLiteral = element { element }
                @return Scala representation of this xml literal
            """
            xLiteralCommon(() =>
                input := parser.`in`
                handle.isPattern := False
                ts = new ArrayBuffer[Tree]
                start = curOffset - 1  # include <, start == parser.in.offset
                tmppos := Span(curOffset)  # Iuli: added this line, as it seems content_LT uses tmppos when creating trees
                content_LT(ts)
                # parse more XML?
                if (charComingAfter(xSpaceOpt()) == c'<'):
                    while:
                        xSpaceOpt()
                        nextch()
                        content_LT(ts)
                        charComingAfter(xSpaceOpt()) == c'<'
                    : ()
                    handle.makeXMLseq(Span(start, curOffset, start), ts, toVector = False)
                else:
                    assert(ts.length == 1, "Require one tree")
                    ts(0)
            , msg => parser.incompleteInputError(msg.toMessage))

        open def xLiteralPattern: Tree =
            """ @see xmlPattern. resynchronizes after successful parse
                @return this xml pattern
            """
            xLiteralCommon(() =>
                input := parser.`in`
                saving[Boolean, Tree](handle.isPattern, handle.isPattern := _):
                    handle.isPattern := True
                    tree = xPattern
                    xSpaceOpt()
                    tree
            , msg => parser.syntaxError(msg.toMessage, curOffset))

        open def escapeToScala[A](op: => A, kind: String): A =
            xEmbeddedBlock := False

            res =
                saving(parser.`in`.currentRegion, parser.`in`.currentRegion := _):
                    lbrace = parser.`in`.newTokenData
                    lbrace.token := LBRACE
                    lbrace.offset := parser.`in`.charOffset - 1
                    lbrace.lastOffset := parser.`in`.lastOffset
                    lbrace.lineOffset := parser.`in`.lineOffset
                    parser.`in`.resume(lbrace)
                    op

            if (parser.`in`.token != RBRACE): reportSyntaxError(" expected end of Scala " + kind)
            res

        open def xEmbeddedExpr: Tree = escapeToScala(parser.block(), "block")

        open def xScalaPatterns: List[Tree] = escapeToScala(parser.patterns(), "pattern")
        """ xScalaPatterns  ::= patterns"""

        open def reportSyntaxError(offset: Int, str: String): Unit =
            parser.syntaxError(str.toMessage, offset)

        open def reportSyntaxError(str: String): Unit =
            reportSyntaxError(curOffset, "in XML literal: " + str)
            nextch()

        open def xPattern: Tree =
            """ '<' xPattern  ::= Name [S] { xmlPattern | '{' pattern3 '}' } ETag
                                | Name [S] '/' '>'
            """
            start = curOffset - 1  # include <
            qname = xName
            debugLastStartElement := (start, qname) :: debugLastStartElement
            xSpaceOpt()
            ts = new ArrayBuffer[Tree]
            isEmptyTag = ch == c'/'
            if (isEmptyTag): nextch()
            xToken(c'>')
            if (not isEmptyTag):
                # recurses until it hits a termination condition, then returns
                def doPattern: Boolean =
                    start1 = curOffset
                    if (xEmbeddedBlock): ts ++= xScalaPatterns
                    else:
                        match ch:
                        case c'<':  # tag
                            nextch()
                            if (ch != c'/'): ts `append` xPattern else: return False  # child  # terminate
                        case c'{{':  # embedded Scala patterns
                            while (ch == c'{{'):
                                nextch()
                                ts ++= xScalaPatterns
                            assert(not xEmbeddedBlock, "problem with embedded block")
                        case SU: raise TruncatedXMLControl
                        case _: #[ text ]# appendText(Span(start1, curOffset, start1), ts, xText)
                        # here xEmbeddedBlock might be true:
                        # if (xEmbeddedBlock) throw new ApplicationError("after:" + text); // assert
                    True

                while (doPattern): ()  # call until false
                xEndTag(qname)
                debugLastStartElement := debugLastStartElement.tail
            handle.makeXMLpat(Span(start, curOffset, start), qname, ts)
    #[ class MarkupParser ]#
