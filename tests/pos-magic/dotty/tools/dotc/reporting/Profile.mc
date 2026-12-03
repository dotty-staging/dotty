# package dotty.tools
# package dotc
# package reporting
from .core import *
from .Contexts import Context, ctx
from .Symbols import Symbol, NoSymbol
from .collection import mutable
from .util import EqHashMap, NoSourcePosition
from .util.Spans import Span, NoSpan
from .Decorators import i
from .parsing.Scanners import Scanner
from .io import AbstractFile
from .annotation.internal import sharable

abstract class Profile:
    def unitProfile(unit: CompilationUnit): Profile.Info
    def recordNewLine()(using Context): Unit
    def recordNewToken()(using Context): Unit
    def recordTasty(size: Int)(using Context): Unit
    def recordMethodSize(meth: Symbol, size: Int, span: Span)(using Context): Unit
    def printSummary()(using Context): Unit

object Profile:
    def current(using Context): Profile =
        run = ctx.run
        if run == None: `None` else: run.profile

    inline val TastyChunkSize = 50
    def chunks(size: Int) = (size + TastyChunkSize - 1) / TastyChunkSize
    case class MethodInfo(meth: Symbol, size: Int, span: Span)
    @sharable object NoInfo extends MethodInfo(NoSymbol, 0, NoSpan)

    open class Info(details: Int):
        var lineCount: Int := 0
        var tokenCount: Int := 0
        var tastySize: Int := 0
        open def complexity: Float = chunks(tastySize).toFloat / lineCount
        open val leading: Array[MethodInfo] = Array.fill[MethodInfo](details)(NoInfo)

        open def recordMethodSize(meth: Symbol, size: Int, span: Span): Unit =
            var i := leading.length
            while i > 0 and leading(i - 1).size < size:
                if i < leading.length: leading(i) := leading(i - 1)
                i -= 1
            if i < leading.length: leading(i) := MethodInfo(meth, size, span)
    end Info

    open class Active(details: Int) extends Profile:
        private val pinfo = new EqHashMap[CompilationUnit, Profile.Info]
        private val junkInfo = new Profile.Info(0)

        private def curInfo(using Context): Profile.Info =
            val unit: CompilationUnit | Null = ctx.compilationUnit
            if unit == None or unit.source.file == None or unit.source.file.isVirtual: junkInfo
            else: unitProfile(unit)

        open def unitProfile(unit: CompilationUnit): Profile.Info =
            pinfo.getOrElseUpdate(unit, new Profile.Info(details))

        open def recordNewLine()(using Context): Unit = curInfo.lineCount += 1
        open def recordNewToken()(using Context): Unit = curInfo.tokenCount += 1
        open def recordTasty(size: Int)(using Context): Unit = curInfo.tastySize += size

        open def recordMethodSize(meth: Symbol, size: Int, span: Span)(using Context): Unit =
            curInfo.recordMethodSize(meth, size, span)

        open def printSummary()(using Context): Unit =
            units =
                rawUnits = pinfo.keysIterator.toArray
                match ctx.settings.VprofileSortedBy.value:
                case "name": rawUnits.sortBy(_.source.name)
                case "path": rawUnits.sortBy(_.source.path)
                case "lines": rawUnits.sortBy(unitProfile(_).lineCount)
                case "tokens": rawUnits.sortBy(unitProfile(_).tokenCount)
                case "complexity": rawUnits.sortBy(unitProfile(_).complexity)
                case _: rawUnits.sortBy(unitProfile(_).tastySize)

            def printHeader(sourceNameWidth: Int, methNameWidth: Int = 0): String =
                prefix =
                    if methNameWidth > 0: s"%-{sourceNameWidth}s %-{methNameWidth}s".format("Sourcefile", "Method")
                    else: s"%-{sourceNameWidth}s".format("Sourcefile")

                layout = s"%-{prefix.length}s %6s %8s %7s %s    %s"
                report.echo(layout.format(prefix, "Lines", "Tokens", "Tasty", " Complexity/Line", "Directory"))
                layout

            def printInfo(layout: String, name: String, info: Profile.Info, path: String) =
                complexity = info.complexity

                explanation =
                    if complexity < 1: "low     "
                    else if complexity < 5: "moderate"
                    else if complexity < 25: "high    "
                    else: "extreme "

                report.echo:
                    layout.format(
                        name,
                        info.lineCount,
                        info.tokenCount,
                        Profile.chunks(info.tastySize),
                        s"{"%6.2f".format(complexity)}  {explanation}",
                        path
                    )

            def safeMax(xs: Array[Int]) = if xs.isEmpty: 10 else: xs.max.max(10).min(50)

            def printAndAggregateSourceInfos(): Profile.Info =
                sourceNameWidth = safeMax(units.map(_.source.name.length))
                layout = printHeader(sourceNameWidth)
                agg = new Profile.Info(details)
                for unit in units:
                    file = unit.source.file
                    info = unitProfile(unit)
                    printInfo(
                        layout,
                        unit.source.name,
                        info,
                        if file == None: "<no file>" else: file.container.map(_.path).getOrElse("<no file>")
                    )
                    agg.lineCount += info.lineCount
                    agg.tokenCount += info.tokenCount
                    agg.tastySize += info.tastySize
                    for Profile.MethodInfo(meth, size, span) in info.leading: agg.recordMethodSize(meth, size, span)
                if units.length > 1:
                    report.echo(s"{"-" * sourceNameWidth}------------------------------------------")
                    printInfo(layout, "Total", agg, "")
                agg

            def printDetails(agg: Profile.Info): Unit =
                sourceNameWidth = safeMax(agg.leading.map(_.meth.source.name.length))
                methNameWidth = safeMax(agg.leading.map(_.meth.name.length))
                report.echo("\nMost complex methods:")
                layout = printHeader(sourceNameWidth, methNameWidth)
                for Profile.MethodInfo(meth, size, span) in agg.leading.reverse:
                    for unit in units.find(_.source.eq(meth.source)):
                        methProfile = new Active(0)
                        methCtx = ctx.fresh.setCompilationUnit(unit)
                        s = Scanner(meth.source, span.start, profile = methProfile)(using methCtx)
                        while s.offset < span.end: s.nextToken()
                        info = methProfile.unitProfile(unit)
                        info.lineCount += 1
                        info.tastySize := size
                        file = meth.source.file
                        header = s"%-{sourceNameWidth}s %-{methNameWidth}s".format(meth.source.name, meth.name)
                        printInfo(
                            layout,
                            header,
                            info,
                            if file == None: "<no file>" else: file.container.map(_.path).getOrElse("<no file>")
                        )

            agg = printAndAggregateSourceInfos()
            if details > 0: printDetails(agg)
        end printSummary
    end Active

    object `None` extends Profile:
        def unitProfile(unit: CompilationUnit) = unsupported("NoProfile.info")
        def recordNewLine()(using Context): Unit = ()
        def recordNewToken()(using Context): Unit = ()
        def recordTasty(size: Int)(using Context): Unit = ()
        def recordMethodSize(meth: Symbol, size: Int, span: Span)(using Context): Unit = ()
        def printSummary()(using Context): Unit = ()
end Profile
