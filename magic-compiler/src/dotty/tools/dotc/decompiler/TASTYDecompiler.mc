# package dotty.tools.dotc.decompiler
from .dotty.tools.dotc.fromtasty import *
from .dotty.tools.dotc.core.Phases import Phase

open class TASTYDecompiler extends TASTYCompiler:
    """ Compiler from tasty to user readable high text representation
        of the compiled scala code.

       @author Nicolas Stucki
    """
    override #[protected]# open def frontendPhases: List[List[Phase]] = List(new ReadTasty) :: #[ Load trees from TASTY files ]# Nil
    override #[protected]# open def picklerPhases: List[List[Phase]] = Nil
    override #[protected]# open def transformPhases: List[List[Phase]] = Nil

    override #[protected]# open def backendPhases: List[List[Phase]] =
        List(new DecompilationPrinter) :: #[ Print all loaded classes ]# Nil
