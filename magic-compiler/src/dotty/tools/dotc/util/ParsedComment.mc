# package dotty.tools.dotc.util
from .dotty.tools.dotc.core.Comments import Comment, docCtx
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Names import TermName
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.printing import SyntaxHighlighting
from scala.Console import BOLD, RESET
from scala.collection.immutable import ListMap

open class ParsedComment(open val comment: Comment):
    """A parsed doc comment.

       @param comment The doc comment to parse
    """
    private type Bounds = (Int, Int)
    """The bounds of a section that represents the [start; end[ char offset
       of the section within this comment's `content`.
    """

    open val content: String = comment.expandedBody.getOrElse(comment.raw)
    """ The content of this comment, after expansion if possible."""

    private lazy val tagIndex: List[Bounds] = CommentParsing.tagIndex(content)
    """ An index that marks all sections boundaries"""

    private lazy val paramDocs: Map[String, Bounds] =
        CommentParsing.paramDocs(content, "@param", tagIndex)
    """Maps a parameter name to the bounds of its doc

       @see paramDoc
    """

    open lazy val mainDoc: String =
        """The "main" documentation for this comment. That is, the comment before any section starts."""
        doc =
            match tagIndex:
            case Nil: content.stripSuffix("*/")
            case (start, _) :: _: content.slice(0, start)

        clean(doc.stripPrefix("/**"))

    open def renderAsMarkdown(using Context): String =
        """Renders this comment as markdown.

           The different sections are formatted according to the mapping in `knownTags`.
        """
        buf = new StringBuilder
        buf.append(mainDoc)
        groupedSections = CommentParsing.groupedSections(content, tagIndex)

        sections =
            [formatted
            for (tag, formatter) in ParsedComment.knownTags
            for boundss in groupedSections.get(tag)
            for texts = boundss.map:
                case (start, end): clean(content.slice(start, end))
            for formatted in formatter(texts)
            ]

        if sections.nonEmpty:
            buf.append(System.lineSeparator + System.lineSeparator)
            sections.foreach: section =>
                buf.append(section)
                buf.append(System.lineSeparator)
        buf.toString
    end renderAsMarkdown

    open def paramDoc(name: TermName): Option[String] =
        """The `@param` section corresponding to `name`.

           @param name The parameter name whose documentation to extract.
           @return The formatted documentation corresponding to `name`.
        """
        paramDocs.get(name.toString).map:
            case (start, end):
                rawContent = content.slice(start, end)
                docContent = ParsedComment.prefixRegex.replaceFirstIn(rawContent, "")
                clean(docContent)

    private def clean(str: String): String = str.stripMargin(c'*').trim
    """Cleans `str`: remove prefixing `*` and trim the string.

       @param str The string to clean
       @return The cleaned string.
    """

object ParsedComment:
    def docOf(symbol: Symbol)(using Context): Option[ParsedComment] =
        """Return the `ParsedComment` associated with `symbol`, if it exists.

           @param symbol The symbol for which to retrieve the documentation
           @return If it exists, the `ParsedComment` for `symbol`.
        """
        documentedSymbol = if (symbol.isPrimaryConstructor): symbol.owner else: symbol
        [new ParsedComment(comment) for docCtx in ctx.docCtx for comment in docCtx.docstring(documentedSymbol)]

    @scala.annotation.internal.sharable private val prefixRegex = "@param\\s+\\w+\\s+".r

    private val knownTags: ListMap[String, TagFormatter] =
        """ A mapping from tag name to `TagFormatter`"""
        ListMap(
            ("@tparam", TagFormatter("Type Parameters", toDescriptionList)),
            ("@param", TagFormatter("Parameters", toDescriptionList)),
            ("@return", TagFormatter("Returns", toMarkdownList)),
            ("@throws", TagFormatter("Throws", toDescriptionList)),
            ("@see", TagFormatter("See Also", toMarkdownList)),
            ("@example", TagFormatter("Examples", toCodeFences("scala"))),
            ("@note", TagFormatter("Note", toMarkdownList)),
            ("@author", TagFormatter("Authors", toMarkdownList)),
            ("@since", TagFormatter("Since", toMarkdownList)),
            ("@version", TagFormatter("Version", toMarkdownList))
        )

    private def toDescriptionList(ctx: Context, items: List[String]): String =
        """Formats a list of items into a list describing them.

           Each element is assumed to consist of a first word, which is the item being described. The rest
           is the description of the item.

           @param items The items to format into a list.
           @return A markdown list of descriptions.
        """
        inContext(ctx):
            formattedItems =
                items.map: p =>
                    val name :: rest = (p.split(" ", 2).toList: @unchecked)
                    s"{bold(name)} {rest.mkString("").trim}"

            toMarkdownList(ctx, formattedItems)

    private def toMarkdownList(ctx: Context, items: List[String]): String =
        """Formats a list of items into a markdown list.

           @param items The items to put in a list.
           @return The list of items, in markdown.
        """
        formattedItems = items.map(_.linesIterator.mkString(System.lineSeparator + "   "))
        formattedItems.mkString(" - ", System.lineSeparator + " - ", "")

    private def toCodeFences(language: String)(ctx: Context, snippets: List[String]): String =
        """If the color is enabled, add syntax highlighting to each of `snippets`, otherwise wrap each
           of them in a markdown code fence.
           The results are put into a markdown list.

           @param language The language to use for the code fences
           @param snippets The list of snippets to format.
           @return A markdown list of code fences.
           @see toCodeFence
        """
        toMarkdownList(ctx, snippets.map(toCodeFence(language)(ctx, _)))

    private def toCodeFence(language: String)(ctx: Context, snippet: String): String =
        """Formats `snippet` for display. If the color is enabled, the syntax is highlighted,
           otherwise the snippet is wrapped in a markdown code fence.

           @param language The language to use.
           @param snippet  The code snippet
           @return `snippet`, wrapped in a code fence.
        """
        inContext(ctx):
            if colorEnabled: SyntaxHighlighting.highlight(snippet)
            else: s"```{language}\n         |{snippet}\n         |```".stripMargin

    private case class TagFormatter(title: String, fn: (Context, List[String]) => String):
        """Format the elements of documentation associated with a given tag using `fn`, and starts the
           section with `title`.

           @param title The title to give to the formatted items.
           @param fn    The formatting function to use.
        """
        def apply(items: List[String])(using Context): Option[String] =
            """Format `item` using `fn` if `items` is not empty.

               @param items The items to format
               @return If items is not empty, the items formatted using `fn`.
            """
            match items:
            case Nil: `None`
            case items: Some(s"{bold(title)}\n                |{fn(ctx, items)}\n                |".stripMargin)

    private def colorEnabled(using Context): Boolean =
        """ Is the color enabled in the context?"""
        ctx.settings.color.value != "never"

    private def bold(str: String)(using Context): String =
        """ Show `str` in bold"""
        if (colorEnabled): s"{BOLD}{str}{RESET}" else: s"**{str}**"
