# package dotty.tools
# package dotc
# package core
from .TypeErrors import CyclicReference
from scala.annotation import tailrec
from scala.collection.mutable import ListBuffer
from .Contexts import *
from .Names import *
from .Phases import *
from .Symbols import *
from .Types import *
from .printing import Printer, Showable
from .printing.Formatting import *
from .printing.Texts import *
from .transform import MegaPhase
from .reporting import Message, NoExplanation
from .Conversion import into

object Decorators:
    """ This object provides useful extension methods for types defined elsewhere"""
    extension (pn: PreName):
        def toTermName: TermName =
            """ Extension methods for toType/TermName methods on PreNames."""
            match pn:
            case (s: String): termName(s)
            case (n: Name): n.toTermName

        def toTypeName: TypeName =
            """ Extension methods for toType/TermName methods on PreNames."""
            match pn:
            case (s: String): typeName(s)
            case (n: Name): n.toTypeName

    extension (s: String):
        def splitWhere(f: Char => Boolean, doDropIndex: Boolean): Option[(String, String)] =
            def splitAt(idx: Int, doDropIndex: Boolean): Option[(String, String)] =
                if (idx == -1): `None` else: Some((s.take(idx), s.drop(if (doDropIndex): idx + 1 else: idx)))

            splitAt(s.indexWhere(f), doDropIndex)

        def indented(width: Int): String =
            padding = " " * width
            padding + s.replace("\n", "\n" + padding)

        def join(sep: String, other: String) =
            if s.isEmpty: other
            else if other.isEmpty: s
            else: s + sep + other

    extension (str: => String):
        def toMessage: Message = NoExplanation(str)(using NoContext)
        """ Convert lazy string to message. To be with caution, since no message-defined
            formatting will be done on the string.
        """

    extension (it: Iterator[Symbol]):
        def findSymbol(p: Symbol => Boolean): Symbol =
            """ Implements a findSymbol method on iterators of Symbols that
                works like find but avoids Option, replacing None with NoSymbol.
            """
            while (it.hasNext):
                sym = it.next()
                if (p(sym)): return sym
            NoSymbol

    extension (tp: Type):
        def withCleanParamNames(using Context): Type =
            """ Replace synthetic parameter names (`x$0`, `x$1`, ...) of any method
                type group in `tp` (recursing through curried `MethodType`s and
                through `PolyType` result types) with dollar-free names (`x0`,
                `x1`, ...). Lets a printed signature be reused as a valid Scala
                identifier - e.g. in stub implementations or "method is not
                defined" diagnostics.
            """
            match tp:
            case (mt: MethodType) if mt.allParamNamesSynthetic:
                newNames = mt.paramNames.zipWithIndex.map((_, i) => termName("x" + i))
                mt.derivedLambdaType(newNames, mt.paramInfos, mt.resType.withCleanParamNames)
            case (mt: MethodType):
                mt.derivedLambdaType(mt.paramNames, mt.paramInfos, mt.resType.withCleanParamNames)
            case (pt: PolyType):
                pt.derivedLambdaType(pt.paramNames, pt.paramInfos, pt.resType.withCleanParamNames)
            case _: tp

    inline val MaxFilterRecursions = 10

    extension [T](xs: List[T]):
        def mapconserve[U](f: T => U): List[U] =
            """ Implements filterConserve, zipWithConserve methods
                on lists that avoid duplication of list nodes where feasible.
            """
            @tailrec def loop(mapped: ListBuffer[U] | Null, unchanged: List[U], pending: List[T]): List[U] =
                if (pending.isEmpty): if (mapped == None): unchanged else: mapped.prependToList(unchanged)
                else:
                    head0 = pending.head
                    head1 = f(head0)
                    if (head1.asInstanceOf[AnyRef] `eq` head0.asInstanceOf[AnyRef]):
                        loop(mapped, unchanged, pending.tail)
                    else:
                        b = if (mapped == None): new ListBuffer[U] else: mapped
                        var xc := unchanged
                        while (xc `ne` pending):
                            b += xc.head
                            xc := xc.tail
                        b += head1
                        tail0 = pending.tail
                        loop(b, tail0.asInstanceOf[List[U]], tail0)

            loop(None, xs.asInstanceOf[List[U]], xs)

        def filterConserve(p: T => Boolean): List[T] =
            """ Like `xs filter p` but returns list `xs` itself  - instead of a copy -
                if `p` is true for all elements.
            """
            def addAll(buf: ListBuffer[T], `from`: List[T], until: List[T]): ListBuffer[T] =
                if `from` `eq` until: buf else: addAll(buf += `from`.head, `from`.tail, until)

            def loopWithBuffer(buf: ListBuffer[T], xs: List[T]): List[T] =
                match xs:
                case x :: xs1:
                    if p(x): buf += x
                    loopWithBuffer(buf, xs1)
                case nil: buf.toList

            def loop(keep: List[T], explore: List[T], keepCount: Int, recCount: Int): List[T] =
                match explore:
                case x :: rest:
                    if p(x): loop(keep, rest, keepCount + 1, recCount)
                    else if keepCount <= 3 and recCount <= MaxFilterRecursions:
                        rest1 = loop(rest, rest, 0, recCount + 1)
                        match keepCount:
                        case 0: rest1
                        case 1: keep.head :: rest1
                        case 2: keep.head :: keep.tail.head :: rest1
                        case 3:
                            tl = keep.tail
                            keep.head :: tl.head :: tl.tail.head :: rest1
                    else: loopWithBuffer(addAll(new ListBuffer[T], keep, explore), rest)
                case nil: keep

            loop(xs, xs, 0, 0)
        end filterConserve

        def zipWithConserve[U, V <: T](ys: List[U])(f: (T, U) => V): List[V] =
            """ Like `xs.lazyZip(ys).map(f)`, but returns list `xs` itself
                - instead of a copy - if function `f` maps all elements of
                `xs` to themselves. Also, it is required that `ys` is at least
                as long as `xs`.
            """
            if (xs.isEmpty or ys.isEmpty): Nil
            else:
                x1 = f(xs.head, ys.head)
                xs1 = xs.tail.zipWithConserve(ys.tail)(f)
                if (x1.asInstanceOf[AnyRef] `eq` xs.head.asInstanceOf[AnyRef]) and (xs1 `eq` xs.tail):
                    xs.asInstanceOf[List[V]]
                else: x1 :: xs1

        def mapWithIndexConserve[U <: T](f: (T, Int) => U): List[U] =
            """ Like `xs.lazyZip(xs.indices).map(f)`, but returns list `xs` itself
                - instead of a copy - if function `f` maps all elements of
                `xs` to themselves.
            """
            @tailrec def addAll(buf: ListBuffer[T], `from`: List[T], until: List[T]): ListBuffer[T] =
                if `from` `eq` until: buf else: addAll(buf += `from`.head, `from`.tail, until)

            @tailrec def loopWithBuffer(buf: ListBuffer[U], explore: List[T], idx: Int): List[U] =
                match explore:
                case Nil: buf.toList
                case t :: rest: loopWithBuffer(buf += f(t, idx), rest, idx + 1)

            @tailrec def loop(keep: List[T], explore: List[T], idx: Int): List[U] =
                match explore:
                case Nil: keep.asInstanceOf[List[U]]
                case t :: rest:
                    u = f(t, idx)
                    if u.asInstanceOf[AnyRef] `eq` t.asInstanceOf[AnyRef]: loop(keep, rest, idx + 1)
                    else:
                        buf = addAll(new ListBuffer[T], keep, explore).asInstanceOf[ListBuffer[U]]
                        loopWithBuffer(buf += u, rest, idx + 1)

            loop(xs, xs, 0)
        end mapWithIndexConserve

        def hasSameLengthAs[U](ys: List[U]): Boolean =
            """ True if two lists have the same length.  Since calling length on linear sequences
                is Θ(n), it is an inadvisable way to test length equality.  This method is Θ(n min m).
            """
            @tailrec def loop(xs: List[T], ys: List[U]): Boolean =
                if (xs.isEmpty): ys.isEmpty else: ys.nonEmpty and loop(xs.tail, ys.tail)

            loop(xs, ys)

        @tailrec def eqElements(ys: List[AnyRef]): Boolean =
            """ Implements filterConserve, zipWithConserve methods
                on lists that avoid duplication of list nodes where feasible.
            """
            match xs:
            case x :: _:
                match ys:
                case y :: _: x.asInstanceOf[AnyRef].eq(y) and xs.tail.eqElements(ys.tail)
                case _: False
            case nil: ys.isEmpty

        def setUnion(ys: List[T]): List[T] = xs ::: ys.filterNot(xs `contains` _)
        """ Union on lists seen as sets"""

        def reduceBalanced(op: (T, T) => T, seqLimit: Int = 100): T =
            """ Reduce left with `op` as long as list `xs` is not longer than `seqLimit`.
                Otherwise, split list in two half, reduce each, and combine with `op`.
            """
            len = xs.length
            if len > seqLimit:
                val (leading, trailing) = xs.splitAt(len / 2)
                op(leading.reduceBalanced(op, seqLimit), trailing.reduceBalanced(op, seqLimit))
            else: xs.reduceLeft(op)

    extension [T, U](xss: List[List[T]]):
        def nestedMap(f: T => U): List[List[U]] =
            match xss:
            case xs :: xss1: xs.map(f) :: xss1.nestedMap(f)
            case nil: Nil

        def nestedMapConserve(f: T => U): List[List[U]] = xss.mapconserve(_.mapconserve(f))

        def nestedZipWithConserve(yss: List[List[U]])(f: (T, U) => T): List[List[T]] =
            xss.zipWithConserve(yss)((xs, ys) => xs.zipWithConserve(ys)(f))

        def nestedExists(p: T => Boolean): Boolean =
            match xss:
            case xs :: xss1: xs.exists(p) or xss1.nestedExists(p)
            case nil: False

        def nestedFind(p: T => Boolean): Option[T] =
            match xss:
            case xs :: xss1: xs.find(p).orElse(xss1.nestedFind(p))
            case nil: `None`

    extension (text: Text) def show(using Context): String = text.mkString(ctx.settings.pageWidth.value)

    extension (names: List[String]):
        def containsPhase(phase: Phase): Boolean =
            """ Test whether a list of strings representing phases contains
                a given phase. See `config.CompilerCommand#explainAdvanced` for the
                exact meaning of "contains" here.
            """
            names.nonEmpty and:
                match phase:
                case (phase: MegaPhase): phase.miniPhases.exists(x => names.containsPhase(x))
                case _:
                    names `exists` local:
                        name =>
                            name == "all" or:
                                strippedName = name.stripSuffix("+")
                                logNextPhase = name != strippedName
                                phase.phaseName.startsWith(strippedName)
                                or (logNextPhase and phase.prev.phaseName.startsWith(strippedName))

    extension [T](x: T):
        def showing[U](op: WrappedResult[U] ?=> String, printer: config.Printers.Printer = config.Printers.default)(using c: Conversion[T, U] | Null = None): T =
            # either the use of `$result` was driven by the expected type of `Shown`
            # which led to the summoning of `Conversion[T, Shown]` (which we'll invoke)
            # or no such conversion was found so we'll consume the result as it is instead
            obj = if c == None: x.asInstanceOf[U] else: c(x)
            printer.println(op(using WrappedResult(obj)))
            x

        def tryToShow(using Context): String =
            """ Instead of `toString` call `show` on `Showable` values, falling back to `toString` if an exception is raised."""
            match x:
            case (x: Showable):
                try: x.show
                except Throwable as _ex_ :
                    match _ex_ :
                    case (ex: CyclicReference): "... (caught cyclic reference) ..."
                    case (ex: Exception) if not ctx.settings.YshowPrintErrors.value:
                        s"... (cannot display due to {ex.className} {ex.getMessage}) ..."
                    case _: raise
            case _: String.valueOf(x)

        def className: String = if x == None: "<null>" else: x.getClass.getSimpleName
        """ Returns the simple class name of `x`."""

    extension [T](x: T):
        def assertingErrorsReported(using Context): T =
            assert(ctx.reporter.errorsReported)
            x

        def assertingErrorsReported(msg: Message)(using Context): T =
            assert(ctx.reporter.errorsReported, msg)
            x

    extension [T <: AnyRef](xs: ::[T]):
        def derivedCons(x1: T, xs1: List[T]) =
            if (xs.head `eq` x1) and (xs.tail `eq` xs1): xs else: x1 :: xs1

    extension (sc: StringContext):
        def i(args: *into[Shown])(using Context): String =
            """ General purpose string formatting"""
            new StringFormatter(sc).assemble(args)

        def em(args: *into[Shown])(using Context): NoExplanation =
            """ Interpolator yielding an error message, which undergoes
                the formatting defined in Message.
            """
            NoExplanation(i(*args))

    extension [T <: AnyRef](arr: Array[T]):
        def binarySearch(x: T | Null): Int =
            java.util.Arrays.binarySearch(arr.asInstanceOf[Array[Object | Null]], x)
