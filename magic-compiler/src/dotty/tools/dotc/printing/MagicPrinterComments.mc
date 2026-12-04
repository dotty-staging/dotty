# package dotty.tools
# package dotc
# package printing
from .core import *
from .Contexts import *
from .Comments import Comment
from .ast.untpd import *
from .util import SourceFile, NoSource
from .Doc import NoEnd

private[printing] trait MagicPrinterComments(sourceComments: List[Comment])(using Context):
    """ The printing of source comments by `MagicPrinter`. Statements and case clauses
        are printed as `Doc.Commented` nodes, and trees inside them as `Doc.Anchored`
        nodes. Once the complete doc of a source is built, `assignComments` assigns each
        comment to one of these nodes, which prints it on the lines around its tree or
        inline next to it. Since comments are assigned only to the nodes of the final
        doc, docs that are built and then discarded during layout do not lose comments.

        `sourceComments` are the comments of the source. Doc comments that are attached
        to definitions are not assigned, since they are printed as docstrings.
    """
    private var allComments: IndexedSeq[Comment] := IndexedSeq()
    """ All source comments, sorted by position"""

    private var comments: IndexedSeq[Comment] := IndexedSeq()
    """ The source comments that are not printed as docstrings, sorted by position"""

    private var claimed: Array[Boolean] := Array()
    """ Which of the `comments` are assigned to a doc?"""

    private var firstUnclaimed := 0
    """ The index of the first comment in `comments` that is not claimed yet"""

    private var commentSource: SourceFile := NoSource
    """ The source of the comments"""

    #[protected]# def initComments(tree: Tree): Unit =
        commentSource := tree.source
        allComments := sourceComments.sortBy(_.span.start).toIndexedSeq
        comments :=
            if sourceComments.isEmpty: IndexedSeq()
            else:
                docSpans = collection.mutable.Set[util.Spans.Span]()

                collectDocs =
                    new UntypedTreeTraverser:
                        def traverse(tree: Tree)(using Context): Unit =
                            match tree:
                            case (tree: MemberDef): tree.rawComment.foreach(c => docSpans += c.span)
                            case _: ()
                            traverseChildren(tree)

                collectDocs.traverse(tree)
                allComments.filterNot(c => docSpans.contains(c.span))
        claimed := new Array(comments.length)
        firstUnclaimed := 0

    private def commented(tree: Tree, doc: Doc, limit: Int, end: Int): Doc =
        """ `doc`, the printed `tree`, as a node that receives the comments around `tree`.
            `limit` is the start of the following tree, or `NoEnd` if there is none, see
            `commentedAll`. If `end` is not `NoEnd`, `tree` is the last of a sequence
            that ends at `end`, and the comments before `end` are printed after `doc`.
        """
        if comments.isEmpty or not tree.span.exists: doc
        else: Doc.Commented(tree.span.start, tree.span.end, limit, end, doc)

    #[protected]# def commentedAll[T <: Tree](trees: List[T], end: Int)(print: T => Doc): List[Doc] =
        """ The printed `trees`, each of which receives the comments around it.
            The comments after the last tree and before `end` are printed after it.
            A comment on the line where the last tree ends belongs to that tree even if
            it comes after `end`, which is the case for Scala's indentation syntax, where
            trees end with their last token.
        """
        buf = collection.mutable.ListBuffer[Doc]()
        var rest := trees
        while rest.nonEmpty:
            t = rest.head
            rest := rest.tail

            doc =
                match rest:
                case next :: _: commented(t, print(t), if next.span.exists: next.span.start else: NoEnd, NoEnd)
                case Nil: commented(t, print(t), NoEnd, end)

            buf += doc
        buf.toList

    #[protected]# def anchored(tree: Tree, doc: Doc): Doc =
        """ `doc`, the printed `tree`, as a node that receives the comments next to `tree`
            on the same line, see `assignComments`.
        """
        if comments.isEmpty or not tree.span.exists or tree.span.isZeroExtent or doc.isEmpty: doc
        else: Doc.Anchored(tree.span.start, tree.span.end, doc)

    #[protected]# def hasOwnLineCommentBefore(tree: Tree): Boolean =
        """ Is there a comment on its own line between the code before `tree` and `tree`?
            Such a comment is printed on the line before `tree`, so `tree` cannot be printed
            on the same line as the code before it, as in `if c: tree`.
        """
        comments.nonEmpty and tree.span.exists and:
            val `from` = codeEndBefore(tree.span.start)
            i = comments.indexWhere(_.span.start >= `from`)
            i >= 0 and comments(i).span.end <= tree.span.start and not sharesLineWithCode(comments(i))

    #[protected]# def continuesLine(start: Int, end: Int): Boolean =
        """ Is the source code from `start` to `end` on the line where the code before
            `start` ends? False if the offsets are not known.
        """
        commentSource.exists and 0 <= start and start < end and end <= commentSource.length
        and commentSource.offsetToLine(codeEndBefore(start)) == commentSource.offsetToLine(end - 1)

    #[protected]# def sourceColumn(offset: Int): Int = commentSource.column(offset)
    """ The column of `offset` in the source of the comments"""

    #[protected]# def isTripleQuoted(comment: Comment): Boolean =
        """ Is `comment` a docstring in triple quotes?"""
        comment.span.exists and commentSource.exists
        and commentSource.textContent.startsWith("\"\"\"", comment.span.start)

    #[protected]# def verbatim(tree: Tree, doc: Doc): Doc =
        """ `doc`, the original source text of `tree`, as a node that drops the comments
            inside `tree`, since they are part of the text.
        """
        if comments.isEmpty: doc else: Doc.Verbatim(tree.span.start, tree.span.end, doc)

    private def claimWhere(offset: Int)(p: Comment => Boolean): List[Comment] =
        """ The unclaimed comments that start before `offset` and satisfy `p`, which are
            claimed by this call.
        """
        buf = collection.mutable.ListBuffer[Comment]()
        var i := firstUnclaimed
        while i < comments.length and comments(i).span.start < offset:
            if not claimed(i) and p(comments(i)):
                claimed(i) := True
                buf += comments(i)
            i += 1
        while firstUnclaimed < comments.length and claimed(firstUnclaimed): firstUnclaimed += 1
        buf.toList

    private def claimBefore(offset: Int): List[Comment] = claimWhere(offset)(_ => True)
    """ The unclaimed comments that start before `offset`, which are claimed by this call"""

    private def claimTrailing(end: Int, limit: Int): Option[Comment] =
        """ The first unclaimed comment, claimed by this call if it is a single-line comment on
            the line where the source text that ends at `end` ends, and it ends before `limit`.
        """
        if firstUnclaimed < comments.length:
            c = comments(firstUnclaimed)
            if c.span.start >= end and (limit == NoEnd or c.span.end <= limit) and not c.raw.contains(c'\n') and commentSource.offsetToLine(c.span.start) == commentSource.offsetToLine((end - 1) `max` 0):
                claimBefore(c.span.end).headOption
            else: `None`
        else: `None`

    #[protected]# def assignComments(tree: Tree, doc: Doc): Doc =
        """ `doc`, the printed `tree`, with all source comments assigned to the `Commented`
            nodes in it. Nodes are visited in the order in which they are printed, and claim
            the pending comments in source order:

             - A node claims the comments before the start of its tree, which are printed
               on the lines before it.
             - Before its first nested node is visited, a node claims the comments in its
               header, i.e. the comments before the last code before the nested node, and
               the comments on the line of that code. In `class C(x: Int /* c1 */) { // c2`,
               these are `c1` and `c2`. Header comments that share a line with code are
               printed at the end of the first line of the node, the others on the lines
               before it.
             - After its nested nodes, a node claims the remaining comments inside its tree.
               These are comments in parts of the tree that are not statements or cases, or
               that are printed in Scala syntax. If the node has no nested nodes, they are
               header comments, otherwise they are printed on the lines after the node.
             - A comment on the line where the tree ends is printed at the end of the last
               line of a single-line node, otherwise on the line after it.
             - The last node of a sequence claims the comments before the end of the enclosing
               tree, which are printed after it.

            `Anchored` nodes, for trees inside statements, claim the comments that can be
            printed inline as `#[...]#` on the same line:

             - Before its nested nodes, a node claims the comments between the code before
               its tree and the start of its tree that share a line with code. These are
               printed before it.
             - After its nested nodes, a node claims the block comments between the end of
               its tree and the following code, provided that code is on the same line.
               These are printed after it. A comment at the end of a line is left for the
               enclosing statement, or for the tree that starts on a following line.

            `Verbatim` nodes, for trees printed with their source text, claim the comments
            inside their trees without printing them, since they are part of the text.
        """
        if comments.isEmpty: doc
        else:
            start = if tree.span.exists: tree.span.start else: 0
            top = Doc.Commented(start, Int.MaxValue, NoEnd, Int.MaxValue, doc)
            enclosing = collection.mutable.Stack[Doc.Commented]()
            top.traverseSlots(
                enter = local:
                    case (a: Doc.Anchored):
                        code = codeEndBefore(a.start)
                        a.before :=
                            claimWhere(a.start)(c => c.span.start >= code and isInlineable(c) and sharesLineWithCode(c)).map:
                                inlineComment
                    case (v: Doc.Verbatim): claimWhere(v.end)(_.span.start >= v.start)
                    case (c: Doc.Commented):
                        for outer in enclosing.headOption:
                            if outer.firstNested == NoEnd:
                                outer.firstNested := c.start
                                addHeader(outer, claimHeader(outer.start, c.start))
                        enclosing.push(c)
                        c.before := commentDocs(claimBefore(c.start), c.start)
                , exit = local:
                    case (a: Doc.Anchored):
                        code = codeStartAfter(a.end)

                        def codeOnSameLine(c: Comment) =
                            code < commentSource.length
                            and commentSource.offsetToLine(code) == commentSource.offsetToLine(c.span.end - 1)

                        a.after :=
                            claimWhere(code)(c => c.span.start >= a.end and isInlineable(c) and codeOnSameLine(c)).map:
                                inlineComment
                    case (_: Doc.Verbatim): ()
                    case (c: Doc.Commented):
                        enclosing.pop()
                        exitCommented(c)
            )
            top

    private def exitCommented(c: Doc.Commented): Unit =
        """ Claim the comments of `c` after its nested nodes, see `assignComments`"""
        inside = claimBefore(c.end)

        late =
            if c.firstNested == NoEnd:
                addHeader(c, inside)
                Nil
            else: commentDocs(inside)

        trailing = claimTrailing(c.end, c.limit).map(commentDoc)

        trailingLine =
            if c.body.isSingleLine:
                c.trailing := trailing
                `None`
            else: trailing

        afterSeq = if c.endOfSeq == NoEnd: Nil else: commentDocs(claimBefore(c.endOfSeq))
        c.after := late ++ trailingLine ++ afterSeq

    private def addHeader(c: Doc.Commented, comments: List[Comment]): Unit =
        """ Add the header `comments` to `c`: comments that share a line with code at the
            end of the first line of `c`, the others on the lines before it.
        """
        val (inline, ownLine) = comments.partition(sharesLineWithCode)
        c.before ++= commentDocs(ownLine)
        c.header := inline.map(commentDoc)

    private def sharesLineWithCode(comment: Comment): Boolean =
        """ Is there code before or after `comment` on the lines where it starts or ends?"""
        def line(offset: Int) = commentSource.offsetToLine(offset)
        codeBefore = codeEndBefore(comment.span.start)
        codeAfter = codeStartAfter(comment.span.end)
        codeBefore > 0 and line(codeBefore - 1) == line(comment.span.start)
        or codeAfter < commentSource.length and line(codeAfter) == line(comment.span.end - 1)

    private def claimHeader(start: Int, nested: Int): List[Comment] =
        """ The pending comments in the header of a tree that starts at `start` and
            that has a nested node that starts at `nested`, see `assignComments`.
        """
        code = codeEndBefore(nested)
        if code <= start: Nil
        else:
            before = claimBefore(code)
            onLine = Iterator.continually(claimTrailing(code, nested)).takeWhile(_.isDefined).flatten.toList
            before ++ onLine

    private def codeEndBefore(offset: Int): Int =
        """ The offset after the last character before `offset` that is neither whitespace
            nor part of a comment.
        """
        content = commentSource.textContent
        var end := offset
        var done := False
        while not done and end > 0:
            if Character.isWhitespace(content(end - 1)): end -= 1
            else:
                # the last comment that starts before `end`
                i = allComments.lastIndexWhere(_.span.start < end)
                if i >= 0 and end <= allComments(i).span.end: end := allComments(i).span.start else: done := True
        end

    private def codeStartAfter(offset: Int): Int =
        """ The offset of the first character at or after `offset` that is neither whitespace
            nor part of a comment.
        """
        content = commentSource.textContent
        var start := offset
        var done := False
        while not done and start < content.length:
            if Character.isWhitespace(content(start)): start += 1
            else:
                i = allComments.indexWhere(_.span.start >= start)
                if i >= 0 and allComments(i).span.start == start: start := allComments(i).span.end
                else: done := True
        start

    private def isInlineable(comment: Comment): Boolean =
        """ Can `comment` be printed as an inline block comment `#[...]#`?"""
        not comment.raw.contains(c'\n') and not comment.raw.contains("#[")
        and not comment.raw.contains("]#")

    private def inlineComment(comment: Comment): String =
        """ `comment` as an inline block comment `#[...]#`"""
        text =
            if comment.raw.startsWith("//"): comment.raw.drop(2).stripSuffix("\r")
            else: comment.raw.stripPrefix("/*").stripSuffix("*/")

        padded = if text.startsWith(" ") and not text.endsWith(" "): text + " " else: text
        s"#[{padded}]#"

    private def commentDocs(comments: List[Comment], next: Int = NoEnd): List[Doc] =
        """ The `comments` as docs, separated by blank lines where the source has blank lines
            between them, and followed by a blank line if there is one before `next`.
        """
        def blankBetween(`from`: Int, to: Int) =
            to != NoEnd and commentSource.offsetToLine(to) - commentSource.offsetToLine(`from`) > 1

        followers = comments.drop(1).map(_.span.start) :+ next
        comments.zip(followers).flatMap: (comment, following) =>
            commentDoc(comment) :: (if blankBetween(comment.span.end, following): Doc.blank :: Nil else: Nil)

    private def commentDoc(comment: Comment): Doc =
        """ A Scala comment as Magic comment lines. Line comments `//...` become `#...`.
            A block comment `/*...*/` on lines of its own becomes a line comment for each of
            its lines, without the leading `*` of lines after the first and without an empty
            first or last line. Lines after the first without a leading `*` are aligned with
            the text of the first line. Other block comments become `#[...]#`, unless they contain
            `#[` or `]#`, in which case each of their lines becomes a line comment. Lines after
            the first are indented relative to the start of the comment.
        """
        def lineComment(text: String) = if text.startsWith("["): "# " + text else: "#" + text  # `#[` would start a block comment

        lines =
            if comment.raw.startsWith("//"): lineComment(comment.raw.drop(2).stripSuffix("\r")) :: Nil
            else:
                body = comment.raw.stripPrefix("/*").stripSuffix("*/")
                column = commentSource.column(comment.span.start)
                val first :: rest = (body.split("\n", -1).toList.map(_.stripSuffix("\r")): @unchecked)
                lines = first :: rest.map(line => line.drop(line.takeWhile(_ == c' ').length `min` column))
                if not sharesLineWithCode(comment):
                    first1 = first.stripPrefix("*")  # the second star of `/**`
                    # Lines without a leading `*` are aligned with the text of the first line
                    textColumn = column + 2

                    rest1 =
                        rest.map: line =>
                            stripped = line.dropWhile(_ == c' ')
                            if stripped.startsWith("*"): stripped.drop(1)
                            else: line.drop(line.takeWhile(_ == c' ').length `min` textColumn)

                    all = first1 :: rest1
                    trimmed = all.dropWhile(_.isBlank).reverse.dropWhile(_.isBlank).reverse
                    (if trimmed.isEmpty: List("") else: trimmed).map(lineComment)
                else if body.contains("#[") or body.contains("]#"): lines.map(lineComment)
                else:
                    opened = ("#[" + lines.head) :: lines.tail
                    last = if opened.last.isBlank: "" else: opened.last  # align `*/` with the comment
                    opened.init :+ (last + "]#")

        lines.tail.foldLeft(Doc(lines.head))((doc, line) => doc.over(Doc(line)))
