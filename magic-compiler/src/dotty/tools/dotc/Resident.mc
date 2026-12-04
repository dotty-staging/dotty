# package dotty.tools
# package dotc
from .core.Contexts import *
from .reporting import Reporter
from java.io import EOFException
from scala.annotation import tailrec

open class Resident extends Driver:
    """ A compiler which stays resident between runs. This is more of a PoC than
        something that's expected to be used often

        Usage:

        > scala dotty.tools.dotc.Resident <options> <initial files>

        dotc> "more options and files to compile"

        ...

        dotc> :reset  // reset all options to the ones passed on the command line

        ...

        dotc> :q     // quit
    """
    object residentCompiler extends Compiler
    override open def sourcesRequired: Boolean = False
    private val quit = ":q"
    private val reset = ":reset"
    private val prompt = "dotc> "

    private def getLine() =
        Console.print(prompt)
        try: scala.io.StdIn.readLine()
        except EOFException: quit

    override def process(args: Array[String], rootCtx: Context): Reporter =
        @tailrec def loop(args: Array[String], prevCtx: Context): Reporter =
            match setup(args, prevCtx):
            case Some((files, ctx)):
                inContext(ctx)(doCompile(residentCompiler, files))
                var nextCtx := ctx
                var line := getLine()
                while (line == reset):
                    nextCtx := rootCtx
                    line := getLine()
                if line.startsWith(quit): ctx.reporter else: loop(line.split("\\s+"), nextCtx)
            case `None`: prevCtx.reporter

        loop(args, rootCtx)
