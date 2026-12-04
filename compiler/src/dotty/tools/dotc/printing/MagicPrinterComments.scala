package dotty.tools
package dotc
package printing

import core.*
import Contexts.*
import Comments.Comment
import ast.untpd.*
import util.{SourceFile, NoSource}
import Doc.NoEnd

/** The printing of source comments by `MagicPrinter`. Statements and case clauses
 *  are printed as `Doc.Commented` nodes, and trees inside them as `Doc.Anchored`
 *  nodes. Once the complete doc of a source is built, `assignComments` assigns each
 *  comment to one of these nodes, which prints it on the lines around its tree or
 *  inline next to it. Since comments are assigned only to the nodes of the final
 *  doc, docs that are built and then discarded during layout do not lose comments.
 *
 *  `sourceComments` are the comments of the source. Doc comments that are attached
 *  to definitions are not assigned, since they are printed as docstrings.
 */
private[printing] trait MagicPrinterComments(sourceComments: List[Comment])(using Context):

  /** All source comments, sorted by position */
  private var allComments: IndexedSeq[Comment] = IndexedSeq()

  /** The source comments that are not printed as docstrings, sorted by position */
  private var comments: IndexedSeq[Comment] = IndexedSeq()

  /** Which of the `comments` are assigned to a doc? */
  private var claimed: Array[Boolean] = Array()

  /** The index of the first comment in `comments` that is not claimed yet */
  private var firstUnclaimed = 0

  /** The source of the comments */
  private var commentSource: SourceFile = NoSource

  protected def initComments(tree: Tree): Unit =
    commentSource = tree.source
    allComments = sourceComments.sortBy(_.span.start).toIndexedSeq
    comments =
      if sourceComments.isEmpty then IndexedSeq()
      else
        val docSpans = collection.mutable.Set[util.Spans.Span]()
        val collectDocs = new UntypedTreeTraverser:
          def traverse(tree: Tree)(using Context): Unit =
            tree match
              case tree: MemberDef => tree.rawComment.foreach(c => docSpans += c.span)
              case _ =>
            traverseChildren(tree)
        collectDocs.traverse(tree)
        allComments.filterNot(c => docSpans.contains(c.span))
    claimed = new Array(comments.length)
    firstUnclaimed = 0

  /** `doc`, the printed `tree`, as a node that receives the comments around `tree`.
   *  `limit` is the start of the following tree, or `NoEnd` if there is none, see
   *  `commentedAll`. If `end` is not `NoEnd`, `tree` is the last of a sequence
   *  that ends at `end`, and the comments before `end` are printed after `doc`.
   */
  private def commented(tree: Tree, doc: Doc, limit: Int, end: Int): Doc =
    if comments.isEmpty || !tree.span.exists then doc
    else Doc.Commented(tree.span.start, tree.span.end, limit, end, doc)

  /** The printed `trees`, each of which receives the comments around it.
   *  The comments after the last tree and before `end` are printed after it.
   *  A comment on the line where the last tree ends belongs to that tree even if
   *  it comes after `end`, which is the case for Scala's indentation syntax, where
   *  trees end with their last token.
   */
  protected def commentedAll[T <: Tree](trees: List[T], end: Int)(print: T => Doc): List[Doc] =
    val buf = collection.mutable.ListBuffer[Doc]()
    var rest = trees
    while rest.nonEmpty do
      val t = rest.head
      rest = rest.tail
      val doc = rest match
        case next :: _ => commented(t, print(t), if next.span.exists then next.span.start else NoEnd, NoEnd)
        case Nil => commented(t, print(t), NoEnd, end)
      buf += doc
    buf.toList

  /** `doc`, the printed `tree`, as a node that receives the comments next to `tree`
   *  on the same line, see `assignComments`.
   */
  protected def anchored(tree: Tree, doc: Doc): Doc =
    if comments.isEmpty || !tree.span.exists || tree.span.isZeroExtent || doc.isEmpty then doc
    else Doc.Anchored(tree.span.start, tree.span.end, doc)

  /** Is there a comment on its own line between the code before `tree` and `tree`?
   *  Such a comment is printed on the line before `tree`, so `tree` cannot be printed
   *  on the same line as the code before it, as in `if c: tree`.
   */
  protected def hasOwnLineCommentBefore(tree: Tree): Boolean =
    comments.nonEmpty && tree.span.exists && {
      val from = codeEndBefore(tree.span.start)
      val i = comments.indexWhere(_.span.start >= from)
      i >= 0 && comments(i).span.end <= tree.span.start && !sharesLineWithCode(comments(i))
    }

  /** Is the source code from `start` to `end` on the line where the code before
   *  `start` ends? False if the offsets are not known.
   */
  protected def continuesLine(start: Int, end: Int): Boolean =
    commentSource.exists && 0 <= start && start < end && end <= commentSource.length
    && commentSource.offsetToLine(codeEndBefore(start)) == commentSource.offsetToLine(end - 1)

  /** The column of `offset` in the source of the comments */
  protected def sourceColumn(offset: Int): Int = commentSource.column(offset)

  /** Is `comment` a docstring in triple quotes? */
  protected def isTripleQuoted(comment: Comment): Boolean =
    comment.span.exists && commentSource.exists
    && commentSource.textContent.startsWith("\"\"\"", comment.span.start)

  /** `doc`, the original source text of `tree`, as a node that drops the comments
   *  inside `tree`, since they are part of the text.
   */
  protected def verbatim(tree: Tree, doc: Doc): Doc =
    if comments.isEmpty then doc else Doc.Verbatim(tree.span.start, tree.span.end, doc)

  /** The unclaimed comments that start before `offset` and satisfy `p`, which are
   *  claimed by this call.
   */
  private def claimWhere(offset: Int)(p: Comment => Boolean): List[Comment] =
    val buf = collection.mutable.ListBuffer[Comment]()
    var i = firstUnclaimed
    while i < comments.length && comments(i).span.start < offset do
      if !claimed(i) && p(comments(i)) then
        claimed(i) = true
        buf += comments(i)
      i += 1
    while firstUnclaimed < comments.length && claimed(firstUnclaimed) do firstUnclaimed += 1
    buf.toList

  /** The unclaimed comments that start before `offset`, which are claimed by this call */
  private def claimBefore(offset: Int): List[Comment] = claimWhere(offset)(_ => true)

  /** The first unclaimed comment, claimed by this call if it is a single-line comment on
   *  the line where the source text that ends at `end` ends, and it ends before `limit`.
   */
  private def claimTrailing(end: Int, limit: Int): Option[Comment] =
    if firstUnclaimed < comments.length then
      val c = comments(firstUnclaimed)
      if c.span.start >= end && (limit == NoEnd || c.span.end <= limit)
          && !c.raw.contains('\n')
          && commentSource.offsetToLine(c.span.start) == commentSource.offsetToLine((end - 1) max 0)
      then claimBefore(c.span.end).headOption
      else None
    else None

  /** `doc`, the printed `tree`, with all source comments assigned to the `Commented`
   *  nodes in it. Nodes are visited in the order in which they are printed, and claim
   *  the pending comments in source order:
   *
   *   - A node claims the comments before the start of its tree, which are printed
   *     on the lines before it.
   *   - Before its first nested node is visited, a node claims the comments in its
   *     header, i.e. the comments before the last code before the nested node, and
   *     the comments on the line of that code. In `class C(x: Int /* c1 */) { // c2`,
   *     these are `c1` and `c2`. Header comments that share a line with code are
   *     printed at the end of the first line of the node, the others on the lines
   *     before it.
   *   - After its nested nodes, a node claims the remaining comments inside its tree.
   *     These are comments in parts of the tree that are not statements or cases, or
   *     that are printed in Scala syntax. If the node has no nested nodes, they are
   *     header comments, otherwise they are printed on the lines after the node.
   *   - A comment on the line where the tree ends is printed at the end of the last
   *     line of a single-line node, otherwise on the line after it.
   *   - The last node of a sequence claims the comments before the end of the enclosing
   *     tree, which are printed after it.
   *
   *  `Anchored` nodes, for trees inside statements, claim the comments that can be
   *  printed inline as `#[...]#` on the same line:
   *
   *   - Before its nested nodes, a node claims the comments between the code before
   *     its tree and the start of its tree that share a line with code. These are
   *     printed before it.
   *   - After its nested nodes, a node claims the block comments between the end of
   *     its tree and the following code, provided that code is on the same line.
   *     These are printed after it. A comment at the end of a line is left for the
   *     enclosing statement, or for the tree that starts on a following line.
   *
   *  `Verbatim` nodes, for trees printed with their source text, claim the comments
   *  inside their trees without printing them, since they are part of the text.
   */
  protected def assignComments(tree: Tree, doc: Doc): Doc =
    if comments.isEmpty then doc
    else
      val start = if tree.span.exists then tree.span.start else 0
      val top = Doc.Commented(start, Int.MaxValue, NoEnd, Int.MaxValue, doc)
      val enclosing = collection.mutable.Stack[Doc.Commented]()
      top.traverseSlots(
        enter = {
          case a: Doc.Anchored =>
            val code = codeEndBefore(a.start)
            a.before = claimWhere(a.start): c =>
              c.span.start >= code && isInlineable(c) && sharesLineWithCode(c)
            .map(inlineComment)
          case v: Doc.Verbatim =>
            claimWhere(v.end)(_.span.start >= v.start)
          case c: Doc.Commented =>
            for outer <- enclosing.headOption if outer.firstNested == NoEnd do
              outer.firstNested = c.start
              addHeader(outer, claimHeader(outer.start, c.start))
            enclosing.push(c)
            c.before = commentDocs(claimBefore(c.start), c.start)
        },
        exit = {
          case a: Doc.Anchored =>
            val code = codeStartAfter(a.end)
            def codeOnSameLine(c: Comment) =
              code < commentSource.length
              && commentSource.offsetToLine(code) == commentSource.offsetToLine(c.span.end - 1)
            a.after = claimWhere(code): c =>
              c.span.start >= a.end && isInlineable(c) && codeOnSameLine(c)
            .map(inlineComment)
          case _: Doc.Verbatim =>
          case c: Doc.Commented =>
            enclosing.pop()
            exitCommented(c)
        })
      top

  /** Claim the comments of `c` after its nested nodes, see `assignComments` */
  private def exitCommented(c: Doc.Commented): Unit =
    val inside = claimBefore(c.end)
    val late =
      if c.firstNested == NoEnd then
        addHeader(c, inside)
        Nil
      else commentDocs(inside)
    val trailing = claimTrailing(c.end, c.limit).map(commentDoc)
    val trailingLine =
      if c.body.isSingleLine then
        c.trailing = trailing
        None
      else trailing
    val afterSeq =
      if c.endOfSeq == NoEnd then Nil else commentDocs(claimBefore(c.endOfSeq))
    c.after = late ++ trailingLine ++ afterSeq

  /** Add the header `comments` to `c`: comments that share a line with code at the
   *  end of the first line of `c`, the others on the lines before it.
   */
  private def addHeader(c: Doc.Commented, comments: List[Comment]): Unit =
    val (inline, ownLine) = comments.partition(sharesLineWithCode)
    c.before ++= commentDocs(ownLine)
    c.header = inline.map(commentDoc)

  /** Is there code before or after `comment` on the lines where it starts or ends? */
  private def sharesLineWithCode(comment: Comment): Boolean =
    def line(offset: Int) = commentSource.offsetToLine(offset)
    val codeBefore = codeEndBefore(comment.span.start)
    val codeAfter = codeStartAfter(comment.span.end)
    codeBefore > 0 && line(codeBefore - 1) == line(comment.span.start)
    || codeAfter < commentSource.length && line(codeAfter) == line(comment.span.end - 1)

  /** The pending comments in the header of a tree that starts at `start` and
   *  that has a nested node that starts at `nested`, see `assignComments`.
   */
  private def claimHeader(start: Int, nested: Int): List[Comment] =
    val code = codeEndBefore(nested)
    if code <= start then Nil
    else
      val before = claimBefore(code)
      val onLine = Iterator.continually(claimTrailing(code, nested)).takeWhile(_.isDefined).flatten.toList
      before ++ onLine

  /** The offset after the last character before `offset` that is neither whitespace
   *  nor part of a comment.
   */
  private def codeEndBefore(offset: Int): Int =
    val content = commentSource.textContent
    var end = offset
    var done = false
    while !done && end > 0 do
      if Character.isWhitespace(content(end - 1)) then end -= 1
      else
        // the last comment that starts before `end`
        val i = allComments.lastIndexWhere(_.span.start < end)
        if i >= 0 && end <= allComments(i).span.end then end = allComments(i).span.start
        else done = true
    end

  /** The offset of the first character at or after `offset` that is neither whitespace
   *  nor part of a comment.
   */
  private def codeStartAfter(offset: Int): Int =
    val content = commentSource.textContent
    var start = offset
    var done = false
    while !done && start < content.length do
      if Character.isWhitespace(content(start)) then start += 1
      else
        val i = allComments.indexWhere(_.span.start >= start)
        if i >= 0 && allComments(i).span.start == start then start = allComments(i).span.end
        else done = true
    start

  /** Can `comment` be printed as an inline block comment `#[...]#`? */
  private def isInlineable(comment: Comment): Boolean =
    !comment.raw.contains('\n') && !comment.raw.contains("#[") && !comment.raw.contains("]#")

  /** `comment` as an inline block comment `#[...]#` */
  private def inlineComment(comment: Comment): String =
    val text =
      if comment.raw.startsWith("//") then comment.raw.drop(2).stripSuffix("\r")
      else comment.raw.stripPrefix("/*").stripSuffix("*/")
    val padded = if text.startsWith(" ") && !text.endsWith(" ") then text + " " else text
    s"#[$padded]#"

  /** The `comments` as docs, separated by blank lines where the source has blank lines
   *  between them, and followed by a blank line if there is one before `next`.
   */
  private def commentDocs(comments: List[Comment], next: Int = NoEnd): List[Doc] =
    def blankBetween(from: Int, to: Int) =
      to != NoEnd && commentSource.offsetToLine(to) - commentSource.offsetToLine(from) > 1
    val followers = comments.drop(1).map(_.span.start) :+ next
    comments.zip(followers).flatMap: (comment, following) =>
      commentDoc(comment) :: (if blankBetween(comment.span.end, following) then Doc.blank :: Nil else Nil)

  /** A Scala comment as Magic comment lines. Line comments `//...` become `#...`.
   *  A block comment `/*...*/` on lines of its own becomes a line comment for each of
   *  its lines, without the leading `*` of lines after the first and without an empty
   *  first or last line. Lines after the first without a leading `*` are aligned with
   *  the text of the first line. Other block comments become `#[...]#`, unless they contain
   *  `#[` or `]#`, in which case each of their lines becomes a line comment. Lines after
   *  the first are indented relative to the start of the comment.
   */
  private def commentDoc(comment: Comment): Doc =
    def lineComment(text: String) = // `#[` would start a block comment
      if text.startsWith("[") then "# " + text else "#" + text
    val lines =
      if comment.raw.startsWith("//") then
        lineComment(comment.raw.drop(2).stripSuffix("\r")) :: Nil
      else
        val body = comment.raw.stripPrefix("/*").stripSuffix("*/")
        val column = commentSource.column(comment.span.start)
        val first :: rest = body.split("\n", -1).toList.map(_.stripSuffix("\r")): @unchecked
        val lines = first :: rest.map(line => line.drop(line.takeWhile(_ == ' ').length min column))
        if !sharesLineWithCode(comment) then
          val first1 = first.stripPrefix("*") // the second star of `/**`
          // Lines without a leading `*` are aligned with the text of the first line
          val textColumn = column + 2
          val rest1 = rest.map: line =>
            val stripped = line.dropWhile(_ == ' ')
            if stripped.startsWith("*") then stripped.drop(1)
            else line.drop(line.takeWhile(_ == ' ').length min textColumn)
          val all = first1 :: rest1
          val trimmed = all.dropWhile(_.isBlank).reverse.dropWhile(_.isBlank).reverse
          (if trimmed.isEmpty then List("") else trimmed).map(lineComment)
        else if body.contains("#[") || body.contains("]#") then lines.map(lineComment)
        else
          val opened = ("#[" + lines.head) :: lines.tail
          val last = if opened.last.isBlank then "" else opened.last // align `*/` with the comment
          opened.init :+ (last + "]#")
    lines.tail.foldLeft(Doc(lines.head))((doc, line) => doc.over(Doc(line)))
