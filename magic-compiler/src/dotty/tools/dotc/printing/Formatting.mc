# package dotty.tools
# package dotc
# package printing
from .core import *
from .Texts import *
from .Types import *
from .Flags import *
from .Symbols import *
from .Contexts import *
from .Decorators import *
from .reporting import Message
from .util import Chars, DiffUtil, SimpleIdentitySet
from .Highlighting import *
from .annotation import nowarn

object Formatting:
    abstract class Delay[T]:
        """ Essentially, a function Context => T, which can be created with `delay`"""
        def apply(c: Context): T

    def delay[T](fn: Context ?=> T): Delay[T] =
        """ Delay a Context => T computation so that it is generated from the embedded
            context of a string formatter instead of the enclosing context. This is needed
            to make disambiguation work for such embedded computations.
        """
        new Delay[T]:
            def apply(c: Context) = fn(using c)

    object ShownDef:
        opaque type Shown = Any
        """ Represents a value that has been "shown" and can be consumed by StringFormatter.
            Not just a string because it may be a Seq that StringFormatter will intersperse with the trailing separator.
            It may also be a CtxShow, which allows the Show instance to finish showing the value with the string
            interpolator's correct context, that is with non-sensical tagging, message limiting, explanations, etc.
        """

        object Shown:
            witness def given_Conversion_A_Shown[A: Show]: Conversion[A, Shown] = Show[A].show(_)

            extension (s: Shown):
                def runCtxShow(using Context): Shown =
                    match s:
                    case (cs: CtxShow): cs.run
                    case _: s

            def toStr(x: Shown)(using Context): String =
                match x:
                case (seq: Seq[_]): seq.map(toStr).mkString("[", ", ", "]")
                case res: res.tryToShow

        from .Shown import runCtxShow

        sealed abstract class Show[-T]:
            def show(x: T): Shown
            """ Show a value T by returning a "shown" result."""

        trait CtxShow:
            def run(using Context): Shown

        @nowarn("id=E197") private inline def CtxShow(inline x: Context ?=> Shown) =  # suppress warning about duplicated anonymous class
            new CtxShow:
                def run(using Context) = x(using ctx)

        private def toStr[A: Show](x: A)(using Context): String = Shown.toStr(toShown(x))
        private def toShown[A: Show](x: A)(using Context): Shown = Show[A].show(x).runCtxShow

        object ShowAny extends Show[Any]:
            """ The base implementation, passing the argument to StringFormatter which will try to `.show` it."""
            def show(x: Any): Shown = x

        class ShowImplicits4:
            witness def given_Show_|[X: Show]: Show[X | Null] =
                new Show[X | Null]:
                    def show(x: X | Null) = if x == None: "null" else: CtxShow(toStr(x))

        class ShowImplicits3 extends ShowImplicits4:
            witness val given_Show_Product: Show[Product] = ShowAny

        class ShowImplicits2 extends ShowImplicits3:
            witness val given_Show_ParamInfo: Show[ParamInfo] = ShowAny

        class ShowImplicits1 extends ShowImplicits2:
            witness val given_Show_ImplicitRef: Show[ImplicitRef] = ShowAny
            witness val given_Show_Designator: Show[Names.Designator] = ShowAny
            witness val given_Show_SrcPos: Show[util.SrcPos] = ShowAny

        object Show extends ShowImplicits1:
            inline def apply[A](using inline z: Show[A]): Show[A] = z

            witness def given_Show_Option[X: Show]: Show[Option[X]] =
                new Show[Option[X]]:
                    def show(x: Option[X]) = CtxShow(x.map(toStr))
            end given_Show_Option

            witness def given_Show_Seq[X: Show]: Show[Seq[X]] =
                new Show[Seq[X]]:
                    def show(x: Seq[X]) = CtxShow(x.map(toStr))

            witness def given_Show_Delay[X: Show]: Show[Delay[X]] =
                new Show:
                    def show(x: Delay[X]) = CtxShow(c ?=> x(c))

            witness object given_Show_Seq extends Show[Seq[Nothing]]:
                def show(x: Seq[Nothing]) = CtxShow(x)

            witness def given_Show_Map[K: Show, V: Show]: Show[Map[K, V]] =
                new Show[Map[K, V]]:
                    def show(x: Map[K, V]) = CtxShow(x.map((k, v) => s"{toStr(k)} => {toStr(v)}"))

            witness def given_Show_*:[H: Show, T <: Tuple: Show]: Show[H *: T] =
                new Show[H *: T]:
                    def show(x: H *: T) = CtxShow(toStr(x.head) *: toShown(x.tail).asInstanceOf[Tuple])

            witness def given_Show_SimpleIdentitySet[X <: AnyRef: Show]: Show[SimpleIdentitySet[X]] =
                new Show[SimpleIdentitySet[X]]:
                    def show(x: SimpleIdentitySet[X]) = summon[Show[List[X]]].show(x.toList)

            witness object given_Show_FlagSet extends Show[FlagSet]:
                def show(x: FlagSet) = x.flagsString

            witness object given_Show_ApproxState extends Show[TypeComparer.ApproxState]:
                def show(x: TypeComparer.ApproxState) = TypeComparer.ApproxState.Repr.show(x)

            witness object given_Show_PurityLevel extends Show[ast.TreeInfo.PurityLevel]:
                def show(x: ast.TreeInfo.PurityLevel) =
                    match x:
                    case ast.TreeInfo.Path: "PurityLevel.Path"
                    case ast.TreeInfo.Pure: "PurityLevel.Pure"
                    case ast.TreeInfo.Idempotent: "PurityLevel.Idempotent"
                    case ast.TreeInfo.Impure: "PurityLevel.Impure"
                    case ast.TreeInfo.PurePath: "PurityLevel.PurePath"
                    case ast.TreeInfo.IdempotentPath: "PurityLevel.IdempotentPath"
                    case _: s"PurityLevel({x.x.toBinaryString})"

            witness object given_Show_Atoms extends Show[Atoms]:
                def show(x: Atoms) =
                    match x:
                    case Atoms.Unknown: "Unknown"
                    case Atoms.Range(lo, hi): CtxShow(s"Range({toStr(lo.toList)}, {toStr(hi.toList)})")
            end given_Show_Atoms

            witness object given_Show_Modifiers extends Show[ast.untpd.Modifiers]:
                def show(x: ast.untpd.Modifiers) =
                    CtxShow:
                        s"Modifiers({toStr(x.flags)}, {toStr(x.privateWithin)}, {toStr(x.annotations)}, {toStr(x.mods)})"

            witness object given_Show_Mod extends Show[ast.untpd.Mod]:
                def show(x: ast.untpd.Mod) = CtxShow(s"Mod({toStr(x.flags)})")

            witness val given_Show_Showable: Show[Showable] = ShowAny
            witness val given_Show_Shown: Show[Shown] = ShowAny
            witness val given_Show_Int: Show[Int] = ShowAny
            witness val given_Show_Char: Show[Char] = ShowAny
            witness val given_Show_Boolean: Show[Boolean] = ShowAny
            witness val given_Show_Integer: Show[Integer] = ShowAny
            witness val given_Show_Long: Show[Long] = ShowAny
            witness val given_Show_String: Show[String] = ShowAny
            witness val given_Show_Class: Show[Class[?]] = ShowAny
            witness val given_Show_Throwable: Show[Throwable] = ShowAny
            witness val given_Show_StringBuffer: Show[StringBuffer] = ShowAny
            witness val given_Show_StringBuilder: Show[StringBuilder] = ShowAny
            witness val given_Show_CompilationUnit: Show[CompilationUnit] = ShowAny
            witness val given_Show_Phase: Show[Phases.Phase] = ShowAny
            witness val given_Show_TyperState: Show[TyperState] = ShowAny
            witness val given_Show_Unit: Show[Unit] = ShowAny
            witness val given_Show_ScalaVersion: Show[config.ScalaVersion] = ShowAny
            witness val given_Show_AbstractFile: Show[io.AbstractFile] = ShowAny
            witness val given_Show_Scanner: Show[parsing.Scanners.Scanner] = ShowAny
            witness val given_Show_SourceFile: Show[util.SourceFile] = ShowAny
            witness val given_Show_Span: Show[util.Spans.Span] = ShowAny
            witness val given_Show_OwnerTree: Show[(_: tasty.TreeUnpickler).OwnerTree] = ShowAny
            witness val given_Show_Value: Show[typer.Inferencing.ForceDegree.Value] = ShowAny
        end Show
    end ShownDef

    from ShownDef export Show, Shown

    class StringFormatter(protected val sc: StringContext):
        """ General purpose string formatter, with the following features:

            1. Invokes the `show` extension method on the interpolated arguments.
            2. Sequences can be formatted using the desired separator between two `%` signs,
               eg `i"myList = (${myList}%, %)"`
            3. Safe handling of multi-line margins. Left margins are stripped on the parts
               of the string context *before* inserting the arguments. That way, we guard
               against accidentally treating an interpolated value as a margin.
        """
        protected def showArg(arg: Any)(using Context): String = arg.tryToShow

        private def treatArg(arg: Shown, suffix: String)(using Context): (String, String) =
            match arg.runCtxShow:
            case (arg: Seq[_]) if suffix.indexOf(c'%') == 0 and suffix.indexOf(c'%', 1) != -1:
                end = suffix.indexOf(c'%', 1)
                sep = StringContext.processEscapes(suffix.substring(1, end).nn)
                (arg.mkString(sep), suffix.substring(end + 1).nn)
            case (arg: Seq[_]): (arg.map(showArg).mkString("[", ", ", "]"), suffix)
            case arg: (showArg(arg), suffix)

        open def assemble(args: Seq[Shown])(using Context): String =
            # compatible with CharArrayReader (not StringOps)
            inline def isLineBreak(c: Char) = c == Chars.LF or c == Chars.FF

            def stripTrailingPart(s: String) =
                val (pre, post) = s.span(c => not isLineBreak(c))
                pre + post.stripMargin

            val (prefix, suffixes) =
                match sc.parts.toList:
                case head :: tail: (head.stripMargin, tail `map` stripTrailingPart)
                case Nil: ("", Nil)
            val (args1, suffixes1) = args.lazyZip(suffixes).map(treatArg(_, _)).unzip
            new StringContext(*(prefix :: suffixes1.toList)).s(*args1)

    def typeDiff(found: Type, expected: Type)(using Context): (String, String) =
        """ This method will produce a colored type diff from the given arguments.
           The idea is to do this for known cases that are useful and then fall back
           on regular syntax highlighting for the cases which are unhandled.

           Please note that if used in combination with `disambiguateTypes` the
           correct `Context` for printing should also be passed when calling the
           method.

           @return the (found, expected, changePercentage) with coloring to
                   highlight the difference
        """
        fnd = found.show
        exp = expected.show
        match DiffUtil.mkColoredTypeDiff(fnd, exp):
        case (fnd1, exp1, change) if change < 0.5 and ctx.settings.color.value != "never": (fnd1, exp1)
        case _: (fnd, exp)

    def hl(s: String)(using Context): String =
        """ Explicit syntax highlighting"""
        SyntaxHighlighting.highlight(s)

    def hlAsKeyword(str: String)(using Context): String =
        """ Explicitly highlight a string with the same formatting as used for keywords"""
        if str.isEmpty or ctx.settings.color.value == "never": str
        else: s"{SyntaxHighlighting.KeywordColor}{str}{SyntaxHighlighting.NoColor}"
