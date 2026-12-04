# package dotty.tools.dotc.decompiler
from java.nio.file import Files
from .dotty.tools import dotc
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.io import AbstractFile

object Main extends dotc.Driver:
    """ Main class of the `dotc -decompiler` decompiler.

       @author Nicolas Stucki
    """
    override #[protected]# def newCompiler(using Context): dotc.Compiler =
        assert(ctx.settings.fromTasty.value)
        if (not ctx.settings.outputDir.isDefault):
            Files.deleteIfExists(ctx.settings.outputDir.value.fileNamed("decompiled.scala").jpath)
        new TASTYDecompiler

    override def setup(args0: Array[String], rootCtx: Context): Option[(List[AbstractFile], Context)] =
        var args := args0.filter(a => a != "-decompile")
        if (not args.contains("-from-tasty")): args := "-from-tasty" +: args
        if (args.contains("-d")): args := "-color:never" +: args
        super.setup(args, rootCtx)
