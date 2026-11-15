# package dotty.tools.dotc
# package decompiler
from java.io import OutputStream, PrintStream
import java.nio.charset.StandardCharsets
import scala.io.Codec
from dotty.tools.dotc.core.Contexts import *
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.io.File
import scala.quoted.runtime.impl.QuotesImpl

class DecompilationPrinter extends Phase:
    """ Phase that prints the trees in all loaded compilation units.

        @author Nicolas Stucki
    """
    override def phaseName: String = "decompilationPrinter"

    override #[protected]# def run(using Context): Unit =
        if (ctx.settings.outputDir.isDefault): printToOutput(System.out)
        else:
            val outputDir = ctx.settings.outputDir.value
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
        val unit = ctx.compilationUnit
        val unitFile = unit.source.toString.replace("\\", "/").replace(".class", ".tasty")
        out.println(s"/** Decompiled from {unitFile} */")
        out.println(QuotesImpl.showDecompiledTree(unit.tpdTree))
