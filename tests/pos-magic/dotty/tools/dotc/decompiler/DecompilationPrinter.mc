# package dotty.tools.dotc
# package decompiler
from java.io import OutputStream, PrintStream
from java.nio.charset import StandardCharsets
from scala.io import Codec
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Phases import Phase
from .dotty.tools.io import File
from scala.quoted.runtime.impl import QuotesImpl

open class DecompilationPrinter extends Phase:
    """ Phase that prints the trees in all loaded compilation units.

        @author Nicolas Stucki
    """
    override open def phaseName: String = "decompilationPrinter"

    override #[protected]# open def run(using Context): Unit =
        if (ctx.settings.outputDir.isDefault): printToOutput(System.out)
        else:
            outputDir = ctx.settings.outputDir.value
            var os: OutputStream | Null := None
            var ps: PrintStream | Null := None
            try:
                os :=
                    File(outputDir.fileNamed("decompiled.scala").path)(using Codec.UTF8).outputStream(append = True)
                ps := new PrintStream(os, #[ autoFlush = ]# False, StandardCharsets.UTF_8.name)
                printToOutput(ps)
            finally:
                if (os `ne` None): os.close()
                if (ps `ne` None): ps.close()

    private def printToOutput(out: PrintStream)(using Context): Unit =
        unit = ctx.compilationUnit
        unitFile = unit.source.toString.replace("\\", "/").replace(".class", ".tasty")
        out.println(s"/** Decompiled from {unitFile} */")
        out.println(QuotesImpl.showDecompiledTree(unit.tpdTree))
