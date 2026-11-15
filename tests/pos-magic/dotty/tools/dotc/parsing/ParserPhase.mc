# package dotty.tools.dotc
# package parsing
from dotty.tools.dotc.config import Config
from dotty.tools.dotc.core.Contexts import Context, ctx
from dotty.tools.dotc.core.Phases import Phase
from dotty.tools.dotc.typer.ImportInfo import withRootImports
from dotty.tools.dotc import CompilationUnit, ast, report
from dotty.tools.dotc.util import NoSourcePosition, SourcePosition
from dotty.tools.dotc.util.Stats import record
from dotty.tools import unsupported

class Parser extends Phase:
    override def phaseName: String = Parser.name
    override def description: String = Parser.description
    # We run TreeChecker only after type checking
    override def isCheckable: Boolean = False

    private[dotc] var firstXmlPos: SourcePosition := NoSourcePosition
    """ The position of the first XML literal encountered while parsing,
        NoSourcePosition if there were no XML literals.
    """

    def parse(using Context): Boolean =
        monitor("parser"):
            val unit = ctx.compilationUnit
            unit.untpdTree :=
                if (unit.isJava): new JavaParsers.JavaParser(unit.source).parse()
                else if unit.isMagic:
                    #println(s"Magic PARSE ${unit.source}")
                    val p = new magic.Parsers.Parser(unit.source)
                    val tree = p.parse()
                    ctx.compilationUnit.comments := p.`in`.comments
                    tree
                else:
                    val p = new Parsers.Parser(unit.source)
                    #  p.in.debugTokenStream = true
                    val tree = p.parse()
                    ctx.compilationUnit.comments := p.`in`.comments
                    if (p.firstXmlPos.exists and not firstXmlPos.exists): firstXmlPos := p.firstXmlPos
                    tree
            if (Config.checkPositions):
                unit.untpdTree.checkPos(nonOverlapping = not unit.isJava and not ctx.reporter.hasErrors)

    override def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        val unitContexts =
            units.traverse: unit =>
                yield:
                    report.inform(s"parsing {unit.source}")
                    ctx.fresh.setCompilationUnit(unit).withRootImports

        val unitContexts0 = [unitContext for unitContext in unitContexts if parse(using unitContext)]
        record("parsedTrees", ast.Trees.ntrees)
        if ctx.settings.YscalaToMagic.value:
            for unitContext in unitContexts0: printAsMagic(using unitContext)
            Nil
        else: unitContexts0.map(_.compilationUnit)

    private def printAsMagic(using Context): Unit =
        """ Print the Scala source of the current unit in Magic syntax"""
        val unit = ctx.compilationUnit
        if not unit.isJava and not unit.isMagic:
            val scalaPrinter = printing.RefinedPrinter(ctx.fresh.setSetting(ctx.settings.color, "never"))
            val printer = printing.MagicPrinter(scalaPrinter, fromScala = True, unit.comments)
            println(printer.toText(unit.untpdTree).mkString())

    #[protected]# def run(using Context): Unit = unsupported("run")

object Parser:
    val name: String = "parser"
    val description: String = "scan and parse sources"
