# package dotty.tools
# package dotc
# package reporting
import java.lang.System.lineSeparator as EOL
from .core.Contexts import *
from .core.Decorators import *
from .io import AbstractFile
from .printing.Highlighting import Blue, Red, Yellow
from .printing import SyntaxHighlighting
from .Diagnostic import *
from .util import SourcePosition, NoSourcePosition
from .util.Chars import LF, CR, FF, SU
from scala.annotation import switch
from scala.collection.mutable import StringBuilder

trait MessageRendering:
    from .MessageRendering import *
    from .Highlight import *
    from .Offsets import *

    private inline val maxRenderedLinesAfterPoint = 3
    """ The maximal number of lines of code that are shown in a message after the
        `^` and error message.
    """

    open def stripColor(str: String): String =
        """ Remove ANSI coloring from `str`, useful for getting real length of
           strings

           @return string stripped of ANSI escape codes
        """
        str.replaceAll("\u001b\\[.*?m", "")

    private def sourceLines(pos: SourcePosition)(using Context, Level, Offset): (List[String], List[String], Int) =
        """ Get the sourcelines before and after the position, as well as the offset
           for rendering line numbers

           @return (lines before error, lines after error, line numbers offset)
        """
        assert(pos.exists and pos.source.file != None and pos.source.file.exists)
        var maxLen := Int.MinValue

        def render(offsetAndLine: (Int, String)): String =
            val (offset1, line) = offsetAndLine
            lineNbr = (pos.source.offsetToLine(offset1) + 1).toString
            prefix = String.format(s"%{offset - 2}s |", lineNbr)
            maxLen := math.max(maxLen, prefix.length)
            lnum = hl(" " * math.max(0, maxLen - prefix.length - 1) + prefix)
            lnum + line.stripLineEnd

        def linesFrom(str: String): List[String] =
            def pred(c: Char) =
                match (c: @switch):
                case LF | CR | FF | SU: True
                case _: False

            val (line, rest0) = str.span(not pred(_))
            val (_, rest) = rest0.span(pred)
            line :: (if (rest.isEmpty): Nil else: linesFrom(rest))

        syntax =
            if (ctx.settings.color.value != "never" and not ctx.isJava):
                SyntaxHighlighting.highlight(pos.linesSlice)
            else: pos.linesSlice

        lines = linesFrom(syntax)
        val (before, after) = pos.beforeAndAfterPoint

        def compress(offsetsAndLines: List[(Int, String)]): List[(Int, String)] =
            if offsetsAndLines.isEmpty: offsetsAndLines
            else:
                compressedLines =
                    if offsetsAndLines.length > maxRenderedLinesAfterPoint:
                        offsetsAndLines.take(maxRenderedLinesAfterPoint - 2) ++ List((offsetsAndLines(maxRenderedLinesAfterPoint - 2)._1, "..."), offsetsAndLines.last)
                    else: offsetsAndLines

                compressedLines

        (before.zip(lines).map(render), compress(after.zip(lines.drop(before.length))).map(render), maxLen)

    private def boxTitle(title: String)(using Context, Level, Offset): String =
        """ Generate box containing the report title

            ```
            -- Error: source.scala ---------------------
            ```
        """
        pageWidth = ctx.settings.pageWidth.value
        line = "-" * (pageWidth - title.length - 4)
        hl(s"-- {title} {line}")

    private def positionMarker(pos: SourcePosition)(using Context, Level, Offset): String =
        """ The position markers aligned under the error

            ```
              |         ^^^^^
            ```
        """
        padding = pos.startColumnPadding

        carets =
            if (pos.startLine == pos.endLine): "^" * math.max(1, pos.endColumn - pos.startColumn) else: "^"

        hl(s"{offsetBox}{padding}{carets}")

    private def offsetBox(using Context, Level, Offset): String =
        """ The horizontal line with the given offset

            ```
              |
            ```
        """
        prefix = " " * (offset - 1)
        hl(s"{prefix}|")

    private def newBox(soft: Boolean = False)(using Context, Level, Offset): String =
        """ The end of a box section

            ```
              |---------------
            ```
            Or if there `soft` is true,
            ```
              |- - - - - - - -
            ```
        """
        pageWidth = ctx.settings.pageWidth.value
        prefix = " " * (offset - 1)
        lineWidth = (pageWidth - offset)
        line = if soft: ("- " * ((lineWidth + 1) / 2)).trim else: "-" * lineWidth
        hl(s"{prefix}|{line}")

    private def endBox(using Context, Level, Offset): String =
        """ The end of a box section

            ```
               ----------------
            ```
        """
        pageWidth = ctx.settings.pageWidth.value
        prefix = " " * (offset - 1)
        line = "-" * (pageWidth - offset)
        hl(s"{prefix} {line}")

    private def errorMsg(pos: SourcePosition, msg: String, addLine: Boolean)(using Context, Level, Offset): String =
        """ The error message (`msg`) aligned under `pos`

           @return aligned error message
        """
        padding =
            msg.linesIterator.foldLeft(pos.startColumnPadding): (pad, line) =>
                lineLength = stripColor(line).length
                maxPad = math.max(0, ctx.settings.pageWidth.value - offset - lineLength) - offset
                if (maxPad < pad.length): " " * maxPad else: pad

        msgStr =
            msg.linesIterator.map(line => offsetBox + (if line.isEmpty: "" else: padding + line)).mkString(EOL)

        if addLine: msgStr + s"{EOL}{offsetBox}" else: msgStr

    # path or munge it to normalize for testing
    #[protected]# open def renderPath(path: String): String = path

    #[protected]# open def posFileStr(pos: SourcePosition): String =
        """ The source file path, line and column numbers from the given SourcePosition"""
        path = renderPath(pos.source.path)
        if pos.exists: s"{path}:{pos.line + 1}:{pos.column}" else: path

    private def posStr(pos: SourcePosition, message: Message, diagnosticString: String)(using Context, Level, Offset): String =
        """ The separator between errors containing the source file and error type

           @return separator containing error location and kind
        """
        assert(
            message.errorId.isActive,
            "|Attempting to use an ErrorMessageID that is marked as inactive.\n         |The ID either needs to be marked as active or you need to use another.".stripMargin
        )
        if (pos.source != NoSourcePosition.source):
            hl:
                realPos = pos.nonInlined
                fileAndPos = posFileStr(realPos)

                errId =
                    if (message.errorId != ErrorMessageID.NoExplanationID):
                        errorNumber = message.errorId.errorNumber
                        s"[E{"0" * (3 - errorNumber.toString.length) + errorNumber}] "
                    else: ""

                kind =
                    if (message.kind == MessageKind.NoKind): diagnosticString
                    else: s"{message.kind.message} {diagnosticString}"

                title = if fileAndPos.isEmpty: s"{errId}{kind}:" else: s"{errId}{kind}: {fileAndPos}"  # this happens in dotty.tools.repl.ScriptedTests // TODO add name of source or remove `:` (and update test files)
                boxTitle(title)
        else: ""
    end posStr

    open def explanation(m: Message)(using Context): String =
        """ Explanation rendered under "Explanation" header"""
        sb =
            new StringBuilder(s"|\n          |{Blue("Explanation").show}\n          |{Blue("===========").show}".stripMargin)

        sb.append(EOL).append(m.explanation)
        if (not m.explanation.endsWith(EOL)): sb.append(EOL)
        sb.toString

    private def appendFilterHelp(dia: Diagnostic, sb: StringBuilder)(using Context, Level, Offset): Unit =
        extension (sb: StringBuilder) def nl: {sb} = sb.append(EOL).append(offsetBox)
        from .dia import msg
        hasId = msg.errorId.errorNumber >= 0
        val (category, origin) =
            match dia:
            case (_: UncheckedWarning): ("unchecked", "")
            case (w: DeprecationWarning): ("deprecation", w.origin)
            case (_: FeatureWarning): ("feature", "")
            case (_: ConfigurationWarning): ("configuration", "")
            case _: ("", "")
        var entitled := False

        def addHelp(what: String)(value: String): Unit =
            if not entitled:
                sb.nl.append("Matching filters for @nowarn or -Wconf:")
                entitled := True
            sb.nl.append("  - ").append(what).append(value)

        if hasId:
            addHelp("id=E")(msg.errorId.errorNumber.toString)
            addHelp("name=")(msg.errorId.productPrefix.stripSuffix("ID"))
        if category.nonEmpty: addHelp("cat=")(category)
        if origin.nonEmpty: addHelp("origin=")(origin)

    open def messageAndPos(dia: Diagnostic)(using Context): String =
        """ The whole message rendered from `dia.msg`.

            For a position in an inline expansion, choose `pos1`
            which is the most specific position in the call written
            by the user. For a diagnostic at EOF, where the last char
            of source text is a newline, adjust the position to render
            before the newline, at the end of the last line of text.

            The rendering begins with a label and position (`posString`).
            Then `sourceLines` with embedded caret `positionMarker`
            and rendered message.

            Then an `Inline stack trace` showing context for inlined code.
            Inlined positions are taken which don't contain `pos1`.
            (That should probably be positions not contained by outermost.)
            Note that position equality includes `outer` position;
            usually we intend to test `contains` or `coincidesWith`.
        """
        # adjust a pos at EOF if preceded by newline
        def adjust(pos: SourcePosition): SourcePosition =
            if pos.span.isSynthetic and pos.span.isZeroExtent and pos.span.exists and pos.span.start == pos.source.length and pos.span.start > 0 and pos.source(pos.span.start - 1) == c'\n':
                pos.withSpan(pos.span.shift(-1))
            else: pos

        msg = dia.msg
        pos = dia.pos
        pos1 = adjust(pos.nonInlined)  # innermost pos contained by call.pos
        outermost = pos.outermost  # call.pos
        inlineStack = pos.inlinePosStack.filterNot(outermost.contains(_))
        witness val given_Level: Level = Level(dia.level)

        witness val given_Offset: Offset =
            maxLineNumber = if pos.exists: (pos1 :: inlineStack).map(_.endLine).max + 1 else: 0
            Offset(maxLineNumber.toString.length + 2)

        sb = StringBuilder()
        posString = posStr(pos1, msg, diagnosticLevel(dia))
        if posString.nonEmpty: sb.append(posString).append(EOL)
        if pos.exists and pos1.exists and pos1.source.file != None and pos1.source.file.exists:
            val (srcBefore, srcAfter, offset) = sourceLines(pos1)
            marker = positionMarker(pos1)
            err = errorMsg(pos1, msg.message, srcAfter.nonEmpty)
            sb.append((srcBefore ::: marker :: err :: srcAfter).mkString(EOL))
            if inlineStack.nonEmpty:
                sb.append(EOL).append(newBox())
                sb.append(EOL).append(offsetBox).append(i"Inline stack trace")
                for inlinedPos in inlineStack:
                    sb.append(EOL).append(newBox(soft = True))
                    sb.append(EOL).append(offsetBox).append(i"This location contains code that was inlined from {pos}")
                    if inlinedPos.source.file != None and inlinedPos.source.file.exists:
                        val (srcBefore, srcAfter, _) = sourceLines(inlinedPos)
                        marker = positionMarker(inlinedPos)
                        sb.append(EOL).append((srcBefore ::: marker :: srcAfter).mkString(EOL))
                sb.append(EOL).append(endBox)
        else: sb.append(msg.message)
        if dia.isVerbose: appendFilterHelp(dia, sb)
        if Diagnostic.shouldExplain(dia):
            sb.append(EOL).append(newBox())
            sb.append(EOL).append(offsetBox).append(" Explanation (enabled by `-explain`)")
            sb.append(EOL).append(newBox(soft = True))
            dia.msg.explanation.split(r"\R").foreach: line =>
                sb.append(EOL).append(offsetBox).append(if line.isEmpty: "" else: " ").append(line)
            sb.append(EOL).append(endBox)
        else if dia.msg.canExplain:
            sb.append(EOL).append(offsetBox)
            sb.append(EOL).append(offsetBox).append:
                " longer explanation available when compiling with `-explain`"
        sb.toString
    end messageAndPos

    private def hl(str: String)(using Context, Level): String =
        match summon[Level].value:
        case interfaces.Diagnostic.ERROR: Red(str).show
        case interfaces.Diagnostic.WARNING: Yellow(str).show
        case interfaces.Diagnostic.INFO: Blue(str).show

    private def diagnosticLevel(dia: Diagnostic): String =
        match dia:
        case (dia: FeatureWarning): "Feature Warning"
        case (dia: DeprecationWarning): "Deprecation Warning"
        case (dia: UncheckedWarning): "Unchecked Warning"
        case (dia: MigrationWarning): "Migration Warning"
        case _:  # Diagnostic isn't sealed (e.g. created in the REPL) so provide a fallback
            match dia.level:
            case interfaces.Diagnostic.ERROR: "Error"
            case interfaces.Diagnostic.WARNING: "Warning"
            case interfaces.Diagnostic.INFO: "Info"

object MessageRendering:
    private object Highlight:
        opaque type Level = Int
        extension (level: Level) def value: Int = level

        object Level:
            def apply(level: Int): Level = level

    private object Offsets:
        """ Size of the left offset added by the box

            ```
            -- Error: ... ------------
            4 |  foo
              |  ^^^
            ^^^ // size of this offset
            ```
        """
        opaque type Offset = Int
        def offset(using o: Offset): Int = o

        object Offset:
            def apply(level: Int): Offset = level
