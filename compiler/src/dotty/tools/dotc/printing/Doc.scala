package dotty.tools
package dotc
package printing

/** A sequence of lines, with indentation levels relative to the first line, which is
 *  how `MagicPrinter` lays out its output. Docs are trees that are flattened into
 *  lines only when rendered, so that combining and indenting docs takes constant
 *  time. Each node caches the properties of its last line that are needed for
 *  further combinations.
 */
private[printing] sealed abstract class Doc:
  import Doc.*

  def isSingleLine: Boolean

  /** The indentation level of the last line, 0 if that line is raw */
  def lastIndent: Int

  /** Is the last line raw, i.e. printed without indentation? */
  def lastIsRaw: Boolean

  /** The length of the last line, not counting indentation */
  def lastWidth: Int

  /** The length of the first line, not counting comments */
  def firstWidth: Int

  def isEmpty: Boolean = isSingleLine && lastWidth == 0

  /** The text of a single-line doc. Multi-line docs are joined with `; `. */
  def text: String = flatten.map(_.text).mkString("; ")

  /** Append `that` to the last line of this doc */
  def ~ (that: Doc): Doc = Beside(this, that)

  def ~ (that: String): Doc = this ~ Doc(that)

  def over(that: Doc): Doc = Above(this, that)

  /** `body` on the following lines, indented relative to the last line of this doc */
  def block(body: Doc): Doc = Above(this, Shift(lastIndent + 1, body))

  def indented: Doc = Shift(1, this)

  def render: Vector[String] =
    flatten.map: line =>
      if line.isRaw then line.text.toString
      else if line.text.isEmpty then ""
      else "    " * line.indent + line.text

  /** The lines of this doc. Docs of long sequences of statements are deeply
   *  nested, so the traversal uses an explicit stack of pending docs, each
   *  with its shift and whether it is joined to the previous line.
   */
  private def flatten: Vector[OutLine] =
    val buf = collection.mutable.ArrayBuffer[OutLine]()
    val pending = collection.mutable.Stack[(Doc, Int, Boolean) | Action]((this, 0, false))
    while pending.nonEmpty do
      pending.pop() match
        case action: Action => action.run()
        case (doc, shift, join) =>
          doc match
            case Single(str, isRaw) =>
              if join then buf.last.text ++= str
              else buf += OutLine(if isRaw then 0 else shift, isRaw, StringBuilder(str))
            case Above(top, bottom) =>
              pending.push((bottom, shift, false))
              pending.push((top, shift, join))
            case Beside(left, right) =>
              pending.push((right, shift + left.lastIndent, true))
              pending.push((left, shift, join))
            case Shift(n, doc) =>
              pending.push((doc, shift + n, join))
            case doc: Commented =>
              pushCommented(doc, shift, join, buf, pending)
            case doc: Anchored =>
              pending.push((doc.expanded, shift, join))
            case doc: Verbatim =>
              pending.push((doc.body, shift, join))
    buf.toVector

  /** Push the lines of `doc` and its comments onto `pending`, so that they are
   *  printed in this order: the comments before the body, the body, and the
   *  comments after it. Single-line header comments are printed at the end of the
   *  first line of the body, and a trailing comment at the end of a single-line
   *  body. If the first line of the body starts a multi-line string, the header
   *  comments are printed on the line before it instead.
   */
  private def pushCommented(doc: Commented, shift: Int, join: Boolean,
      buf: collection.mutable.ArrayBuffer[OutLine],
      pending: collection.mutable.Stack[(Doc, Int, Boolean) | Action]): Unit =
    val hasBody = !doc.body.isEmpty || doc.before.isEmpty && doc.header.isEmpty && doc.after.isEmpty
    val (inlineHeader, headerLines) =
      if hasBody && doc.header.forall(_.isSingleLine) then (doc.header, Nil) else (Nil, doc.header)
    val lines = doc.before ++ headerLines
    val bodyJoin = join && lines.isEmpty
    for d <- doc.after.reverse do pending.push((d, shift, false))
    if hasBody then
      if doc.body.isSingleLine then
        val suffix = inlineHeader ++ doc.trailing.toList
        val main = if suffix.isEmpty then doc.body else Beside(doc.body, Doc(commentSuffix(suffix)))
        pending.push((main, shift, bodyJoin))
      else if inlineHeader.isEmpty then
        pending.push((doc.body, shift, bodyJoin))
      else
        var first = 0
        def addHeader(): Unit =
          val line = buf(first)
          if first + 1 < buf.length && buf(first + 1).isRaw then
            buf.insert(first, OutLine(line.indent, false, StringBuilder(commentSuffix(inlineHeader).trim)))
          else line.text ++= commentSuffix(inlineHeader)
        pending.push(Action(() => addHeader()))
        pending.push((doc.body, shift, bodyJoin))
        pending.push(Action(() => first = if bodyJoin then buf.length - 1 else buf.length))
    for (d, i) <- lines.zipWithIndex.reverse do pending.push((d, shift, join && i == 0))

  /** Visit the `Slot` nodes of this doc in the order in which they are printed.
   *  `enter` is called before the nested nodes of a node are visited, `exit` after.
   */
  def traverseSlots(enter: Slot => Unit, exit: Slot => Unit): Unit =
    val pending = collection.mutable.Stack[Doc | Exit](this)
    while pending.nonEmpty do
      pending.pop() match
        case Above(top, bottom) => pending.push(bottom); pending.push(top)
        case Beside(left, right) => pending.push(right); pending.push(left)
        case Shift(_, doc) => pending.push(doc)
        case doc: Slot =>
          if !doc.visited then // a doc that is printed twice gets its comments only once
            doc.visited = true
            enter(doc)
            pending.push(Exit(doc))
            pending.push(doc.body)
        case Exit(doc) => exit(doc)
        case _: Single =>
end Doc

private[printing] object Doc:

  /** An unknown source offset */
  val NoEnd = -1

  def apply(str: String): Doc = Single(str, isRaw = false)

  /** A line that is printed as is, without indentation */
  def raw(str: String): Doc = Single(str, isRaw = true)

  def lines(docs: List[Doc]): Doc =
    val nonEmpty = docs.filterNot(_.isEmpty)
    if nonEmpty.isEmpty then Doc("") else nonEmpty.reduceLeft(_.over(_))

  def blank: Doc = Doc("")

  private case class Single(str: String, isRaw: Boolean) extends Doc:
    def isSingleLine = true
    def lastIndent = 0
    def lastIsRaw = isRaw
    def lastWidth = str.length
    def firstWidth = str.length

  private case class Above(top: Doc, bottom: Doc) extends Doc:
    def isSingleLine = false
    val lastIndent = bottom.lastIndent
    val lastIsRaw = bottom.lastIsRaw
    val lastWidth = bottom.lastWidth
    val firstWidth = top.firstWidth

  /** The first line of `right` appended to the last line of `left`. The other lines
   *  of `right` are indented relative to the last line of `left`.
   */
  private case class Beside(left: Doc, right: Doc) extends Doc:
    val isSingleLine = left.isSingleLine && right.isSingleLine
    val lastIsRaw = if right.isSingleLine then left.lastIsRaw else right.lastIsRaw
    val lastIndent =
      if right.isSingleLine then left.lastIndent
      else if right.lastIsRaw then 0
      else left.lastIndent + right.lastIndent
    val lastWidth =
      if right.isSingleLine then left.lastWidth + right.lastWidth else right.lastWidth
    val firstWidth =
      if left.isSingleLine then left.lastWidth + right.firstWidth else left.firstWidth

  /** `body`, the printed tree that spans `start` to `end` in the source, together
   *  with the source comments that are assigned to it after the complete doc is built.
   *  The layout properties are those of `body`.
   */
  sealed abstract class Slot(val start: Int, val end: Int, val body: Doc) extends Doc:
    def isSingleLine = body.isSingleLine
    def lastIndent = body.lastIndent
    def lastIsRaw = body.lastIsRaw
    def lastWidth = body.lastWidth
    def firstWidth = body.firstWidth

    /** Has this node been visited by `traverseSlots`? */
    var visited = false

  /** A statement or case clause, which receives comments on the lines around it.
   *  The other parameters are explained at `MagicPrinterComments.commented`.
   */
  final class Commented(start: Int, end: Int, val limit: Int, val endOfSeq: Int, body: Doc)
  extends Slot(start, end, body):

    /** The start of the first nested node, or `NoEnd` if there is none */
    var firstNested: Int = NoEnd

    /** Comments on the lines before `body` */
    var before: List[Doc] = Nil

    /** A comment at the end of the last line of `body` */
    var trailing: Option[Doc] = None

    /** Comments on the lines after `body` */
    var after: List[Doc] = Nil

    /** Comments in the header of the tree, i.e. the part before its nested nodes */
    var header: List[Doc] = Nil

  /** The source text of a tree, which already contains the comments inside the tree */
  final class Verbatim(start: Int, end: Int, body: Doc) extends Slot(start, end, body)

  /** A tree inside a statement, which receives comments on the same line */
  final class Anchored(start: Int, end: Int, body: Doc) extends Slot(start, end, body):

    /** Comments printed before `body` */
    var before: List[String] = Nil

    /** Comments printed after `body` */
    var after: List[String] = Nil

    def expanded: Doc =
      val withBefore = if before.isEmpty then body else Beside(Doc(before.map(_ + " ").mkString), body)
      if after.isEmpty then withBefore else Beside(withBefore, Doc(after.map(" " + _).mkString))

  /** Single-line comments, as text that is appended to a line */
  private def commentSuffix(comments: List[Doc]): String =
    comments.map("  " + _.text).mkString

  private case class Exit(doc: Slot)

  /** An action to perform during `flatten` */
  private class Action(val run: () => Unit)

  private case class Shift(n: Int, doc: Doc) extends Doc:
    def isSingleLine = doc.isSingleLine
    def lastIsRaw = doc.lastIsRaw
    val lastIndent = if doc.lastIsRaw then 0 else n + doc.lastIndent
    def lastWidth = doc.lastWidth
    def firstWidth = doc.firstWidth

  /** A line of rendered output, with an absolute indentation level */
  private class OutLine(val indent: Int, val isRaw: Boolean, val text: StringBuilder)
end Doc
