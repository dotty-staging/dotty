# package dotty.tools
# package dotc
# package printing
private[printing] sealed trait Doc:
    """ A sequence of lines, with indentation levels relative to the first line, which is
        how `MagicPrinter` lays out its output. Docs are trees that are flattened into
        lines only when rendered, so that combining and indenting docs takes constant
        time. Each node caches the properties of its last line that are needed for
        further combinations.
    """
    from Doc import *
    def isSingleLine: Boolean

    def lastIndent: Int
    """ The indentation level of the last line, 0 if that line is raw"""

    def lastIsRaw: Boolean
    """ Is the last line raw, i.e. printed without indentation?"""

    def lastWidth: Int
    """ The length of the last line, not counting indentation"""

    def firstWidth: Int
    """ The length of the first line, not counting comments"""

    def isEmpty: Boolean = isSingleLine and lastWidth == 0

    def text: String = flatten.map(_.text).mkString("; ")
    """ The text of a single-line doc. Multi-line docs are joined with `; `."""

    def ~(that: Doc): Doc = Beside(self, that)
    """ Append `that` to the last line of this doc"""

    def ~(that: String): Doc = self ~ Doc(that)
    def over(that: Doc): Doc = Above(self, that)

    def block(body: Doc): Doc = Above(self, Shift(lastIndent + 1, body))
    """ `body` on the following lines, indented relative to the last line of this doc"""

    def indented: Doc = Shift(1, self)

    def render: Vector[String] =
        flatten.map: line =>
            if line.isRaw: line.text.toString
            else if line.text.isEmpty: ""
            else: "    " * line.indent + line.text

    private def flatten: Vector[OutLine] =
        """ The lines of this doc. Docs of long sequences of statements are deeply
            nested, so the traversal uses an explicit stack of pending docs, each
            with its shift and whether it is joined to the previous line.
        """
        val buf = collection.mutable.ArrayBuffer[OutLine]()
        val pending = collection.mutable.Stack[(Doc, Int, Boolean) | Action]((self, 0, False))
        while pending.nonEmpty:
            match pending.pop():
            case (action: Action): action.run()
            case (doc, shift, join):
                match doc:
                case Single(str, isRaw):
                    if join: buf.last.text ++= str
                    else: buf += OutLine(if isRaw: 0 else: shift, isRaw, StringBuilder(str))
                case Above(top, bottom):
                    pending.push((bottom, shift, False))
                    pending.push((top, shift, join))
                case Beside(left, right):
                    pending.push((right, shift + left.lastIndent, True))
                    pending.push((left, shift, join))
                case Shift(n, doc): pending.push((doc, shift + n, join))
                case (doc: Commented): pushCommented(doc, shift, join, buf, pending)
                case (doc: Anchored): pending.push((doc.expanded, shift, join))
                case (doc: Verbatim): pending.push((doc.body, shift, join))
        buf.toVector

    private def pushCommented(doc: Commented, shift: Int, join: Boolean, buf: collection.mutable.ArrayBuffer[OutLine], pending: collection.mutable.Stack[(Doc, Int, Boolean) | Action]): Unit =
        """ Push the lines of `doc` and its comments onto `pending`, so that they are
            printed in this order: the comments before the body, the body, and the
            comments after it. Single-line header comments are printed at the end of the
            first line of the body, and a trailing comment at the end of a single-line
            body. If the first line of the body starts a multi-line string, the header
            comments are printed on the line before it instead.
        """
        val hasBody =
            not doc.body.isEmpty or doc.before.isEmpty and doc.header.isEmpty and doc.after.isEmpty

        val (inlineHeader, headerLines) =
            if hasBody and doc.header.forall(_.isSingleLine): (doc.header, Nil) else: (Nil, doc.header)
        val lines = doc.before ++ headerLines
        val bodyJoin = join and lines.isEmpty
        for d in doc.after.reverse: pending.push((d, shift, False))
        if hasBody:
            if doc.body.isSingleLine:
                val suffix = inlineHeader ++ doc.trailing.toList
                val main = if suffix.isEmpty: doc.body else: Beside(doc.body, Doc(commentSuffix(suffix)))
                pending.push((main, shift, bodyJoin))
            else if inlineHeader.isEmpty: pending.push((doc.body, shift, bodyJoin))
            else:
                var first := 0

                def addHeader(): Unit =
                    val line = buf(first)
                    if first + 1 < buf.length and buf(first + 1).isRaw:
                        buf.insert(first, OutLine(line.indent, False, StringBuilder(commentSuffix(inlineHeader).trim)))
                    else: line.text ++= commentSuffix(inlineHeader)

                pending.push(Action(() => addHeader()))
                pending.push((doc.body, shift, bodyJoin))
                pending.push(Action(() => first := if bodyJoin: buf.length - 1 else: buf.length))
        for (d, i) in lines.zipWithIndex.reverse: pending.push((d, shift, join and i == 0))

    def traverseSlots(enter: Slot => Unit, exit: Slot => Unit): Unit =
        """ Visit the `Slot` nodes of this doc in the order in which they are printed.
            `enter` is called before the nested nodes of a node are visited, `exit` after.
        """
        val pending = collection.mutable.Stack[Doc | Exit](self)
        while pending.nonEmpty:
            match pending.pop():
            case Above(top, bottom):
                pending.push(bottom)
                pending.push(top)
            case Beside(left, right):
                pending.push(right)
                pending.push(left)
            case Shift(_, doc): pending.push(doc)
            case (doc: Slot):  # a doc that is printed twice gets its comments only once
                if not doc.visited:
                    doc.visited := True
                    enter(doc)
                    pending.push(Exit(doc))
                    pending.push(doc.body)
            case Exit(doc): exit(doc)
            case (_: Single): ()
end Doc

private[printing] object Doc:
    val NoEnd = -1
    """ An unknown source offset"""

    def apply(str: String): Doc = Single(str, isRaw = False)

    def raw(str: String): Doc = Single(str, isRaw = True)
    """ A line that is printed as is, without indentation"""

    def lines(docs: List[Doc]): Doc =
        val nonEmpty = docs.filterNot(_.isEmpty)
        if nonEmpty.isEmpty: Doc("") else: nonEmpty.reduceLeft(_.over(_))

    def blank: Doc = Doc("")

    private case class Single(str: String, isRaw: Boolean) extends Doc:
        def isSingleLine = True
        def lastIndent = 0
        def lastIsRaw = isRaw
        def lastWidth = str.length
        def firstWidth = str.length

    private case class Above(top: Doc, bottom: Doc) extends Doc:
        def isSingleLine = False
        val lastIndent = bottom.lastIndent
        val lastIsRaw = bottom.lastIsRaw
        val lastWidth = bottom.lastWidth
        val firstWidth = top.firstWidth

    private case class Beside(left: Doc, right: Doc) extends Doc:
        """ The first line of `right` appended to the last line of `left`. The other lines
            of `right` are indented relative to the last line of `left`.
        """
        val isSingleLine = left.isSingleLine and right.isSingleLine
        val lastIsRaw = if right.isSingleLine: left.lastIsRaw else: right.lastIsRaw

        val lastIndent =
            if right.isSingleLine: left.lastIndent
            else if right.lastIsRaw: 0
            else: left.lastIndent + right.lastIndent

        val lastWidth = if right.isSingleLine: left.lastWidth + right.lastWidth else: right.lastWidth
        val firstWidth = if left.isSingleLine: left.lastWidth + right.firstWidth else: left.firstWidth

    sealed trait Slot(val start: Int, val end: Int, val body: Doc) extends Doc:
        """ `body`, the printed tree that spans `start` to `end` in the source, together
            with the source comments that are assigned to it after the complete doc is built.
            The layout properties are those of `body`.
        """
        def isSingleLine = body.isSingleLine
        def lastIndent = body.lastIndent
        def lastIsRaw = body.lastIsRaw
        def lastWidth = body.lastWidth
        def firstWidth = body.firstWidth

        var visited := False
        """ Has this node been visited by `traverseSlots`?"""

    class Commented(start: Int, end: Int, val limit: Int, val endOfSeq: Int, body: Doc) extends Slot(start, end, body):
        """ A statement or case clause, which receives comments on the lines around it.
            The other parameters are explained at `MagicPrinterComments.commented`.
        """
        var firstNested: Int := NoEnd
        """ The start of the first nested node, or `NoEnd` if there is none"""

        var before: List[Doc] := Nil
        """ Comments on the lines before `body`"""

        var trailing: Option[Doc] := `None`
        """ A comment at the end of the last line of `body`"""

        var after: List[Doc] := Nil
        """ Comments on the lines after `body`"""

        var header: List[Doc] := Nil
        """ Comments in the header of the tree, i.e. the part before its nested nodes"""

    class Verbatim(start: Int, end: Int, body: Doc) extends Slot(start, end, body)
    """ The source text of a tree, which already contains the comments inside the tree"""

    class Anchored(start: Int, end: Int, body: Doc) extends Slot(start, end, body):
        """ A tree inside a statement, which receives comments on the same line"""
        var before: List[String] := Nil
        """ Comments printed before `body`"""

        var after: List[String] := Nil
        """ Comments printed after `body`"""

        def expanded: Doc =
            val withBefore = if before.isEmpty: body else: Beside(Doc(before.map(_ + " ").mkString), body)
            if after.isEmpty: withBefore else: Beside(withBefore, Doc(after.map(" " + _).mkString))

    private def commentSuffix(comments: List[Doc]): String = comments.map("  " + _.text).mkString
    """ Single-line comments, as text that is appended to a line"""

    private case class Exit(doc: Slot)

    private class Action(val run: () => Unit)
    """ An action to perform during `flatten`"""

    private case class Shift(n: Int, doc: Doc) extends Doc:
        def isSingleLine = doc.isSingleLine
        def lastIsRaw = doc.lastIsRaw
        val lastIndent = if doc.lastIsRaw: 0 else: n + doc.lastIndent
        def lastWidth = doc.lastWidth
        def firstWidth = doc.firstWidth

    private class OutLine(val indent: Int, val isRaw: Boolean, val text: StringBuilder)
    """ A line of rendered output, with an absolute indentation level"""
end Doc
