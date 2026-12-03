# package dotty.tools.dotc
# package printing
from scala.annotation.internal import sharable

object Texts:
    @sharable private val ansi = java.util.regex.Pattern.compile("\u001b\\[\\d+m")
    private val indentMargin: Int = 2

    into sealed abstract class Text:
        def relems: List[Text]
        """ The sub-elements of this text in reverse order"""

        def isEmpty: Boolean =
            match self:
            case Str(s): s.isEmpty
            case Fluid(relems): relems `forall` (_.isEmpty)
            case Vertical(relems): relems.isEmpty

        #                 Str Ver Clo Flu
        # isVertical       F   T   F   F
        # isClosed         F   T   T   F
        # isFluid          F   F   T   T
        # isSplittable     F   F   F   T
        def isVertical: Boolean = isInstanceOf[Vertical]
        def isClosed: Boolean = isVertical or isInstanceOf[Closed]
        def isFluid: Boolean = isInstanceOf[Fluid]
        def isSplittable: Boolean = isFluid and not isClosed
        def close: Text = if isSplittable: Closed(relems) else: self

        def remaining(width: Int): Int =
            match self:
            case Str(s): width - lengthWithoutAnsi(s)
            case Fluid(Nil): width
            case Fluid(last :: prevs):
                r = last.remaining(width)
                if (r < 0): r else: Fluid(prevs).remaining(r)
            case Vertical(_): -1

        def lastLine: String =
            match self:
            case Str(s): s
            case _: relems.head.lastLine

        def appendToLastLine(that: Text): Text =
            match that:
            case Str(s2):
                match self:
                case Str(s1): Str(s1 + s2)
                case Fluid(Str(s1) :: prev): Fluid(Str(s1 + s2) :: prev)
                case Fluid(relems): Fluid(that :: relems)
                case Vertical(_): raise new IllegalArgumentException("Unexpected Vertical.appendToLastLine")
            case Fluid(relems): relems.reverse.foldLeft(self)(_.appendToLastLine(_))
            case Vertical(_):
                raise new IllegalArgumentException("Unexpected Text.appendToLastLine(Vertical(...))")

        private def appendIndented(that: Text)(width: Int): Text =
            Fluid(that.layout(width - indentMargin).indented :: self.relems)

        private def append(width: Int)(that: Text): Text =
            if self.isEmpty: that.layout(width)
            else if that.isEmpty: self
            else if that.isVertical: appendIndented(that)(width)
            else if self.isVertical: Fluid(that.layout(width) :: self.relems)
            else if that.remaining(width - lengthWithoutAnsi(lastLine)) >= 0: appendToLastLine(that)
            else if that.isSplittable: that.relems.reverse.foldLeft(self)(_.append(width)(_))
            else: appendIndented(that)(width)

        private def lengthWithoutAnsi(str: String): Int = ansi.matcher(str).replaceAll("").length

        def layout(width: Int): Text =
            match self:
            case Str(s): self
            case Fluid(relems): relems.reverse.foldLeft(Str(""): Text)(_.append(width)(_))
            case Vertical(relems): Vertical(relems.map(_.layout(width)))

        def map(f: String => String): Text =
            match self:
            case Str(s): Str(f(s))
            case Fluid(relems): Fluid(relems.map(_.map(f)))
            case Vertical(relems): Vertical(relems.map(_.map(f)))

        def stripPrefix(pre: String): Text =
            match self:
            case Str(s): if s.startsWith(pre): s.drop(pre.length) else: s
            case Fluid(relems):
                elems = relems.reverse
                head = elems.head.stripPrefix(pre)
                if head `eq` elems.head: self else: Fluid((head :: elems.tail).reverse)
            case Vertical(relems):
                elems = relems.reverse
                head = elems.head.stripPrefix(pre)
                if (head `eq` elems.head): self else: Vertical((head :: elems.tail).reverse)

        private def indented: Text =
            match self:
            case Str(s): Str((" " * indentMargin) + s)
            case Fluid(relems): Fluid(relems `map` (_.indented))
            case Vertical(relems): Vertical(relems `map` (_.indented))

        private def stripTrailingSpaces(s: String): String =
            var end := s.length
            while end > 0 and s.charAt(end - 1) == c' ': end -= 1
            if end == s.length: s else: s.substring(0, end)

        def print(sb: StringBuilder): Unit =
            match self:
            case Str(s): sb.append(stripTrailingSpaces(s))
            case _:
                var follow := False
                for elem in relems.reverse:
                    if follow: sb.append(System.lineSeparator)
                    elem.print(sb)
                    follow := True

        def mkString(width: Int = Int.MaxValue): String =
            sb = new StringBuilder
            # width display can be upto a range "n-n" where 1 <= n <= maxLine+1
            layout(width).print(sb)
            sb.toString

        def ~(that: Text): Text =
            if self.isEmpty: that
            else if that.isEmpty: self
            else:
                match self:
                case Fluid(relems1) if not isClosed:
                    match that:
                    case Fluid(relems2) if not that.isClosed: Fluid(relems2 ++ relems1)
                    case _: Fluid(that +: relems1)
                case _:
                    match that:
                    case Fluid(relems2) if not that.isClosed: Fluid(relems2 :+ self)
                    case _: Fluid(that :: self :: Nil)

        def ~~(that: Text): Text =
            if self.isEmpty: that
            else if that.isEmpty: self
            else: Fluid(that :: Str(" ") :: self :: Nil)

        def over(that: Text): Vertical =
            if self.isVertical: Vertical(that :: self.relems) else: Vertical(that :: self :: Nil)

    object Text:
        def apply(): Text = Str("")
        """ The empty text"""

        def apply(xs: Iterable[Text], sep: String = " "): Text =
            """ A concatenation of elements in `xs` and interspersed with
                separator strings `sep`.
            """
            if sep == "\n": lines(xs)
            else:
                ys = xs.filterNot(_.isEmpty)
                if ys.isEmpty: Str("") else: ys.reduceRight((a, b) => (a ~ sep).close ~ b)

        def lines(xs: Iterable[Text]): Vertical = Vertical(xs.toList.reverse)
        """ The given texts `xs`, each on a separate line"""

        extension (text: => Text) def provided(cond: Boolean): Text = if (cond): text else: Str("")

    case class Str(s: String) extends Text:
        override def relems: List[Text] = List(self)
        override def toString = s"Str({s})"

    case class Vertical(relems: List[Text]) extends Text
    case class Fluid(relems: List[Text]) extends Text

    open class Closed(relems: List[Text]) extends Fluid(relems):
        override open def productPrefix = "Closed"

    witness val given_Conversion_String_Text: Conversion[String, Text] = Str(_)

    extension (s: String):
        def ~(that: Text): Text = Str(s) ~ that
        """ Concatenations of texts with a string on the left, which would otherwise need
            a conversion of the string to a text in a selection
        """

        def ~~(that: Text): Text = Str(s) ~~ that
        """ Concatenations of texts with a string on the left, which would otherwise need
            a conversion of the string to a text in a selection
        """
