# package dotty.tools
# package dotc
# package typer
from ast import *
from Trees import *
from core import *
from Contexts import *
from Constants import *
from Symbols import *
from parsing.Parsers import Parser
from parsing import Tokens
from util import SourceFile
from dotty.tools.dotc.reporting import Diagnostic, Reporter
from dotty.tools.dotc.printing.Formatting.ShownDef.Shown import runCtxShow

trait SpecStrings:
    " Spec strings are a representation of programmer's intent that guides\n completions by coding agents. They are enabled under the experimental\n `magic` language import:\n\n ```\n    import language.experimental.magic\n ```\n\n The syntax of a spec strings is like a dedented string literal (see SIP 72) where the\n opening quote is followed by `spec`. Example:\n\n   '''spec\n   Parse date string into `Date` structure\n   '''\n\n Spec strings are formatted in markdown syntax. The result of parsing and typing\n a spec string is an interpolated string literal. Like other interpolated  literals\n this is represented internally by a selection identifier (`\\$spec` in this case) on\n a string context that represents a string with holes and typed argument expressions\n that go in the holes.\n\n The backtick code regions in markdown trigger \"soft\" string interpolations. That is,\n the compiler will try to parse, resolve and type-check the identifiers, expressions,\n or types in backticks and, if successful, turn them into interpolated expressions\n embedded in the string. IDEs should render well-typed content differently from ill-typed\n content. Well-typed content supports full editing actions including hyperlinking and\n global renaming. Ill-typed content still lets the program as a whole compile, but hover\n on such content could reveal error messages such as \"not found\" or \"type mismatch\"\n as warnings.\n\n For instance, we could have defined a format for dates somewhere under the\n name `formatSchema`. Then the following spec string could refer to it like this:\n\n   '''spec\n   Parse date string into a `Date` structure. The string is in the format given by `formatSchema`.\n   '''\n\n This string will be represented internally as follows:\n\n ```\n    scala.compiletime.$spec(\n      StringContext(\n        \"    \\n   Parse date string into `\",\n        \"` structure. The string is in the format given by `\",\n        \"`.\\n    \"\n      )(scala.compiletime.$wrappedType[Date], formatString)\n ```\n\n Notes:\n\n   - The compiler can parse single line or multi-line code blocks\n   - Each code block is first attempted to be parsed and typechecked\n     as the contents of a `{...}` block. If that succeeds, the expression\n     if treated as interpolated argument. E.g. formatString in the previous\n     example. If parsing or typechecking as an expression fails, the code\n     is parsed and typechecked as a type. If that succeeds, the type is\n     wrapped in `compiletime.$wrappedType` and treated as an interpolated\n     argument. E.g. Date in the previous example.\n   - If neither parse and typecheck works, the errors of the first attempt,\n     when the code block was treated as an expression, are produced as warnings\n     whereas the code block is kept without extraction in the surrounding string.\n   - The compiletime `$spec` function is a unit-valued inline function that collapses\n     calls to just `()`. That is, spec strings have no significant runtime\n     representation.\n   - The purpose of the compile-time representation of a spec string is as\n     a means to support navigation by users and to keep the program consistent\n     under use actions such as global renames."
    val self: Typer
    from tpd import *

    private def reportWarnings(nestedCtx: Context)(using Context): Unit =
        nestedCtx.reporter.mapBufferedMessages:
            case (err: Diagnostic.Error): Diagnostic.Warning(err.msg, err.pos)
            case dia: dia
        nestedCtx.reporter.flush()

    type QuoteSpan = (start: Int, end: Int, nquotes: Int)

    def firstQuoteSpan(str: String, startFrom: Int): Option[QuoteSpan] =
        """ The interval defining the first code in `...` or ```...```"""
        val opening = str.indexOf("`", #[fromIndex =]# startFrom)
        if opening >= 0:
            var start := opening + 1
            while start < str.length and str(start) == "`": start += 1
            val nquotes = start - opening

            def findClosing(start: Int): Option[QuoteSpan] =
                val closing = str.indexOf("`", #[fromIndex =]# start)
                if closing < 0: `None`
                else if str.startsWith("`" * nquotes, closing): Some((opening, closing, nquotes))
                else: findClosing(closing + 1)

            findClosing(start)
        else: `None`

    def tryAnalyze(start: Int, end: Int, parse: Parser => untpd.Tree, typeCheck: untpd.Tree => Context ?=> tpd.Tree)(using Context): untpd.TypedSplice | Context =
        """ Try to analyze code block between `start` and `end` source offsets, using
            parsing operation `parse` and type-checking operation `typeCheck`. If
            successful, return the resulting tree as a TypedSplice tree. If
            there were errors return a context containing the error reporter.
        """
        val nestedCtx = ctx.fresh.setNewTyperState()
        inContext(nestedCtx):
            val parser = Parser(ctx.compilationUnit.source, start, end)
            val untpdExpr = parse(parser)
            parser.accept(Tokens.EOF)
            if ctx.reporter.hasErrors: nestedCtx
            else:
                val tpdExpr = typeCheck(untpdExpr)
                if ctx.reporter.hasErrors: nestedCtx else: untpd.TypedSplice(tpdExpr)

    private def extractBackquoted(strLit: untpd.Literal, startFrom: Int = 0)(using Context): List[untpd.Tree] =
        """ Try to extract all backquoted code blocks in `strLit`, starting from
            the startFrom index of the contained string.
        """
        val Literal(Constant(str: String)) = strLit.runtimeChecked
        match firstQuoteSpan(str, startFrom):
        case Some((opening, closing, nquotes)):
            val startOffset = strLit.span.start
            val startParse = startOffset + opening + nquotes
            val endParse = startOffset + closing

            #println(s"str /$str/ starting at ${ctx.compilationUnit.source.content().slice(startOffset, startOffset + 10).mkString("[",",","]")}")
            #println(s"starting $nquotes at ${ctx.compilationUnit.source.content().slice(startParse, startParse + 10).mkString("[",",","]")}")

            def extract(tree: untpd.Tree) =
                val prefix =
                    Literal(Constant(str.take(opening + nquotes))).withSpan:
                        strLit.span.withEnd(startOffset + opening + nquotes)

                val suffix =
                    Literal(Constant(str.drop(closing))).withSpan(strLit.span.withStart(startOffset + closing))

                untpd.Thicket(prefix, tree) :: extractBackquoted(suffix, nquotes)

            match tryAnalyze(startParse, endParse, _.block(simplify = True), typed(_)):
            case (failCtx: Context):
                match tryAnalyze(startParse, endParse, _.typ(), typedType(_)):
                case (failCtx2: Context):
                    reportWarnings(failCtx)
                    extractBackquoted(strLit, closing + 1)
                case untpd.TypedSplice(splice):
                    extract(untpd.TypedSplice(ref(defn.Compiletime_wrappedType).appliedToTypeTree(splice)))
            case (tree: untpd.TypedSplice): extract(tree)
        case `None`: strLit :: Nil

    def processSpecSegment(tree: untpd.Tree)(using Context): List[untpd.Tree] =
        """ Process an interpolated spec string segment"""
        match tree:
        case Thicket(strLit :: expr :: Nil):
            match processSpecSegment(strLit).runtimeChecked:
            case _ :: Nil: tree :: Nil  # no change
            case prefix :+ last: prefix :+ untpd.Thicket(last :: expr :: Nil)
        case (strLit: Literal): extractBackquoted(strLit, 0)

    def processSpec(segments: List[untpd.Tree])(using Context): List[untpd.Tree] =
        segments.flatMap(processSpecSegment)
    """ Process an interpolated spec string consisting of given segments"""
