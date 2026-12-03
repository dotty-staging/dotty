# package dotty.tools.dotc
# package transform.localopt
from scala.annotation import tailrec
from scala.collection.mutable import ListBuffer
from scala.util.matching.Regex import Match
from .dotty.tools.dotc.ast.tpd import Match as _, *
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core.Phases import typerPhase
from .dotty.tools.dotc.reporting.messages import BadFormatInterpolation
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.dotc.util.chaining import *

open class TypedFormatChecker(partsElems: List[Tree], parts: List[String], args: List[Tree])(using Context):
    """ Formatter string checker."""
    open val argTypes = args.map(_.tpe)
    open val actuals = ListBuffer.empty[Tree]
    # count of args, for checking indexes
    open val argc = argTypes.length

    # Pick the first runtime type which the i'th arg can satisfy.
    # If conversion is required, implementation must emit it.
    open def argType(argi: Int, types: *Type): Type =
        require(argi < argc, s"{argi} out of range picking from {types}")
        tpe = argTypes(argi)
        types.find(t => t != defn.AnyType and argConformsTo(argi, tpe, t)).orElse(types.find(t => t != defn.AnyType and argConvertsTo(argi, tpe, t))).orElse(types.find(t => t == defn.AnyType and argConformsTo(argi, tpe, t))).getOrElse:
            report.argError(s"Found: {tpe.show}, Required: {types.map(_.show).mkString(", ")}", argi)
            actuals += args(argi)
            types.head

    object formattableTypes:
        val FormattableType = requiredClassRef("java.util.Formattable")
        val BigIntType = requiredClassRef("scala.math.BigInt")
        val BigDecimalType = requiredClassRef("scala.math.BigDecimal")
        val CalendarType = requiredClassRef("java.util.Calendar")
        val DateType = requiredClassRef("java.util.Date")

    from .formattableTypes import *

    open def argConformsTo(argi: Int, arg: Type, target: Type): Boolean =
        (arg <:< target).tap(if _: actuals += args(argi))

    open def argConvertsTo(argi: Int, arg: Type, target: Type): Boolean =
        from .typer.Implicits import SearchSuccess
        atPhase(typerPhase):
            match ctx.typer.inferView(args(argi), target):
            case SearchSuccess(view, ref, _, _):
                actuals += view
                True
            case _: False

    # match a conversion specifier
    open val formatPattern = "%(?:(\\d+)\\$)?([-#+ 0,(<]+)?(\\d+)?(\\.\\d+)?([tT]?[%a-zA-Z])?".r

    # ordinal is the regex group index in the format pattern
    enum SpecGroup:
        case Spec, Index, Flags, Width, Precision, CC

    from .SpecGroup import *

    open def checked: (List[String], List[Tree]) =
        """ For N part strings and N-1 args to interpolate, normalize parts and check arg types.

            Returns normalized part strings and args, where args correspond to conversions in tail of parts.
        """
        amended = ListBuffer.empty[String]
        convert = ListBuffer.empty[Conversion]

        def checkPart(part: String, n: Int): Unit =
            matches = formatPattern.findAllMatchIn(part)

            def insertStringConversion(): Unit =
                amended += "%s" + part
                cv = Conversion.stringXn(n)
                cv.accepts(argType(n - 1, defn.AnyType))
                convert += cv
                cv.lintToString(argTypes(n - 1))

            def errorLeading(op: Conversion) =
                op.errorAt(Spec)(s"conversions must follow a splice; {Conversion.literalHelp}")

            def accept(op: Conversion): Unit =
                if not op.isLeading: errorLeading(op)
                op.accepts(argType(n - 1, *op.acceptableVariants))
                amended += part
                convert += op
                op.lintToString(argTypes(n - 1))

            # after the first part, a leading specifier is required for the interpolated arg; %s is supplied if needed
            if n == 0: amended += part
            else if not matches.hasNext: insertStringConversion()
            else:
                cv = Conversion(matches.next(), n)
                if cv.isLiteral: insertStringConversion()
                else if cv.isIndexed: if cv.index.getOrElse(-1) == n: accept(cv) else: insertStringConversion()
                else if not cv.isError: accept(cv)
            # any remaining conversions in this part must be either literals or indexed
            while matches.hasNext:
                cv = Conversion(matches.next(), n)
                if n == 0 and cv.hasFlag(c'<'): cv.badFlag(c'<', "No last arg")
                else if not cv.isLiteral and not cv.isIndexed: errorLeading(cv)
        end checkPart

        # The Magic scanner already processed the escapes in the parts of a Magic `f` string
        isMagic = partsElems.headOption.exists(_.source.ext.isMagic)

        @tailrec def loop(remaining: List[String], n: Int): Unit =
            match remaining:
            case part0 :: remaining:
                part =
                    if isMagic: part0
                    else:
                        try: StringContext.processEscapes(part0)
                        except Throwable @annotation.nowarn as t:
                            report.partError(t.getMessage, index = n, offset = 0)
                            ""

                checkPart(part, n)
                loop(remaining, n + 1)
            case Nil: ()

        loop(parts, n = 0)
        if reported: (Nil, Nil)  # on error, Transform.checked will revert to unamended inputs
        else:
            assert(
                argc == actuals.size,
                s"Expected {argc} args but got {actuals.size} for [{parts.mkString(", ")}]"
            )
            (amended.toList, actuals.toList)
    end checked

    extension (descriptor: Match):
        open def at(g: SpecGroup): Int = descriptor.start(g.ordinal)
        open def end(g: SpecGroup): Int = descriptor.end(g.ordinal)
        open def offset(g: SpecGroup, i: Int = 0): Int = at(g) + i
        open def group(g: SpecGroup): Option[String] = Option(descriptor.group(g.ordinal))
        open def stringOf(g: SpecGroup): String = group(g).getOrElse("")
        open def intOf(g: SpecGroup): Option[Int] = group(g).map(_.toInt)

    extension (inline value: Boolean):
        inline #[infix]# def `or`(inline body: => Unit): Boolean =
            value or:
                body
                False

        inline #[infix]# def `and`(inline body: => Unit): Boolean =
            value and:
                body
                True

    enum Kind:
        case StringXn, HashXn, BooleanXn, CharacterXn, IntegralXn, FloatingPointXn, DateTimeXn, LiteralXn, ErrorXn

    from .Kind import *

    class Conversion(val descriptor: Match, val argi: Int, val kind: Kind):
        """ A conversion specifier matched in the argi'th string part, with `argc` arguments to interpolate."""
        # the descriptor fields
        val index: Option[Int] = descriptor.intOf(Index)
        val flags: String = descriptor.stringOf(Flags)
        val width: Option[Int] = descriptor.intOf(Width)
        val precision: Option[Int] = descriptor.group(Precision).map(_.drop(1).toInt)
        val op: String = descriptor.stringOf(CC)

        # the conversion char is the head of the op string (but see DateTimeXn)
        val cc: Char =
            match kind:
            case ErrorXn: if op.isEmpty: c'?' else: op(0)
            case DateTimeXn: if op.length <= 1: c'?' else: op(1)
            case StringXn: if op.isEmpty: c's' else: op(0)  # accommodate the default %s
            case _: op(0)

        def isIndexed: Boolean = index.nonEmpty or hasFlag(c'<')
        def isError: Boolean = kind == ErrorXn
        def isLiteral: Boolean = kind == LiteralXn
        # descriptor is at index 0 of the part string
        def isLeading: Boolean = descriptor.at(Spec) == 0

        # true if passes.
        def verify: Boolean =
            # various assertions
            def goodies = goodFlags and goodIndex
            def noFlags = flags.isEmpty `or` errorAt(Flags)("flags not allowed")
            def noWidth = width.isEmpty `or` errorAt(Width)("width not allowed")
            def noPrecision = precision.isEmpty `or` errorAt(Precision)("precision not allowed")

            def only_-(msg: String) =
                badFlags =
                    flags.filterNot:
                        case c'-' | c'<': True
                        case _: False

                badFlags.isEmpty `or` badFlag(badFlags(0), s"Only '-' allowed for {msg}")

            def goodFlags =
                badFlags = flags.filterNot(okFlags.contains)
                for f in badFlags: badFlag(f, s"Illegal flag '{f}'")
                badFlags.isEmpty

            def goodIndex =
                if index.nonEmpty and hasFlag(c'<'):
                    warningAt(Index)("Argument index ignored if '<' flag is present")
                okRange = index.map(i => i > 0 and i <= argc).getOrElse(True)
                (okRange or hasFlag(c'<')) `or` errorAt(Index)("Argument index out of range")

            # begin verify
            match kind:
            case StringXn: goodies
            case BooleanXn: goodies
            case HashXn: goodies
            case CharacterXn: goodies and noPrecision and only_-("c conversion")
            case IntegralXn:
                def `d_#` = (cc == c'd' and hasFlag(c'#')) `and` badFlag(c'#', "# not allowed for d conversion")

                def x_comma =
                    (cc != c'd' and hasFlag(c',')) `and` badFlag(c',', "',' only allowed for d conversion of integral types")

                goodies and noPrecision and not `d_#` and not x_comma
            case FloatingPointXn:
                goodies and:
                    match cc:
                    case c'a' | c'A':
                        badFlags = ",(".filter(hasFlag)
                        (noPrecision and badFlags.isEmpty) `or` badFlags.foreach(badf => badFlag(badf, s"'{badf}' not allowed for a, A"))
                    case _: True
            case DateTimeXn:
                def hasCC = (op.length == 2) `or` errorAt(CC)("Date/time conversion must have two characters")

                def goodCC =
                    "HIklMSLNpzZsQBbhAaCYyjmdeRTrDFc".contains(cc) `or` errorAt(CC, 1)(s"'{cc}' doesn't seem to be a date or time conversion")

                goodies and hasCC and goodCC and noPrecision and only_-("date/time conversions")
            case LiteralXn:
                match op:
                case "%":
                    (goodies and noPrecision) `and` width.foreach(_ => warningAt(Width)("width ignored on literal"))
                case "n": noFlags and noWidth and noPrecision
            case ErrorXn:
                errorAt(CC)(s"illegal conversion character '{cc}'")
                False
        end verify

        # is the specifier OK with the given arg
        def accepts(arg: Type): Boolean =
            match kind:
            case BooleanXn if arg != defn.BooleanType:
                warningAt(CC):
                    "non-Boolean value formats as \"true\" for non-null references and boxed primitives, otherwise \"false\""
                True
            case IntegralXn if arg != BigIntType:
                match cc:
                case c'o' | c'x' | c'X' if hasAnyFlag("+ ("):
                    "+ (".filter(hasFlag).foreach: bad =>
                        badFlag(bad, s"only use '{bad}' for BigInt conversions to o, x, X")
                    False
                case _: True
            case _: True

        def lintToString(arg: Type): Unit =
            def checkIsStringify(tp: Type): Boolean =
                match tp.widen:
                case OrType(tp1, tp2): checkIsStringify(tp1) or checkIsStringify(tp2)
                case tp:
                    not (tp =:= defn.StringType) and:
                        tp =:= defn.UnitType and:
                            warningAt(CC)("interpolated Unit value")
                            True
                        or not tp.isPrimitiveValueType and:
                            warningAt(CC)("interpolation uses toString")
                            True

            if ctx.settings.Whas.toStringInterpolated and kind == StringXn: (checkIsStringify(arg): Unit)

        # what arg type if any does the conversion accept
        def acceptableVariants: List[Type] =
            match kind:
            case StringXn: if hasFlag(c'#'): FormattableType :: Nil else: defn.AnyType :: Nil
            case BooleanXn: defn.BooleanType :: defn.NullType :: defn.AnyType :: Nil  # warn if not boolean
            case HashXn: defn.AnyType :: Nil
            case CharacterXn: defn.CharType :: defn.ByteType :: defn.ShortType :: defn.IntType :: Nil
            case IntegralXn:
                defn.IntType :: defn.LongType :: defn.ByteType :: defn.ShortType :: BigIntType :: Nil
            case FloatingPointXn: defn.DoubleType :: defn.FloatType :: BigDecimalType :: Nil
            case DateTimeXn: defn.LongType :: CalendarType :: DateType :: Nil
            case LiteralXn: Nil
            case ErrorXn: Nil

        # what flags does the conversion accept?
        private def okFlags: String =
            match kind:
            case StringXn: "-#<"
            case BooleanXn | HashXn: "-<"
            case LiteralXn: "-"
            case _: "-#+ 0,(<"

        def hasFlag(f: Char) = flags.contains(f)
        def hasAnyFlag(fs: String) = fs.exists(hasFlag)

        def badFlag(f: Char, msg: String) =
            i =
                match flags.indexOf(f):
                case -1: 0
                case j: j

            errorAt(Flags, i)(msg)

        def errorAt(g: SpecGroup, i: Int = 0)(msg: String) =
            report.partError(msg, argi, descriptor.offset(g, i), descriptor.end(g))

        def warningAt(g: SpecGroup, i: Int = 0)(msg: String) =
            report.partWarning(msg, argi, descriptor.offset(g, i), descriptor.end(g))

    object Conversion:
        def apply(m: Match, i: Int): Conversion =
            match m.group(CC):
            case Some(cc):
                xn =
                    match cc(0):
                    case c's' | c'S': StringXn
                    case c'h' | c'H': HashXn
                    case c'b' | c'B': BooleanXn
                    case c'c' | c'C': CharacterXn
                    case c'd' | c'o' | c'x' | c'X': IntegralXn
                    case c'e' | c'E' | c'f' | c'g' | c'G' | c'a' | c'A': FloatingPointXn
                    case c't' | c'T': DateTimeXn
                    case c'%' | c'n': LiteralXn
                    case _: ErrorXn

                new Conversion(m, i, xn).tap(_.verify)
            case `None`:
                new Conversion(m, i, ErrorXn).tap: _ =>
                    _.errorAt(Spec)(s"Missing conversion operator in '{m.matched}'; {literalHelp}")
        end apply

        # construct a default %s conversion
        def stringXn(i: Int): Conversion =
            new Conversion(formatPattern.findAllMatchIn("%").next(), i, StringXn)

        val literalHelp = "use %% for literal %, %n for newline"
    end Conversion

    var reported := False

    private def partPosAt(index: Int, offset: Int, end: Int) =
        pos = partsElems(index).sourcePos
        bgn = pos.span.start + offset
        fin = if end < 0: pos.span.end else: pos.span.start + end
        pos.withSpan(Span(start = bgn, end = fin, point = bgn))

    extension (r: {report}):
        open def argError(message: String, index: Int): Unit =
            r.error(BadFormatInterpolation(message), args(index).srcPos).tap(_ => reported := True)

        open def partError(message: String, index: Int, offset: Int, end: Int = -1): Unit =
            r.error(BadFormatInterpolation(message), partPosAt(index, offset, end)).tap(_ => reported := True)

        open def partWarning(message: String, index: Int, offset: Int, end: Int): Unit =
            r.warning(BadFormatInterpolation(message), partPosAt(index, offset, end))
end TypedFormatChecker
