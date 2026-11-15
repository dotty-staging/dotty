# package dotty.tools.dotc.decompiler
from dotty.tools.dotc.fromtasty import *
import dotty.tools.dotc.core.Phases.Phase

class TASTYDecompiler extends TASTYCompiler:
    """ Compiler from tasty to user readable high text representation
        of the compiled scala code.

       @author Nicolas Stucki
    """
    override #[protected]# def frontendPhases: List[List[Phase]] = List(new ReadTasty) :: #[ Load trees from TASTY files ]# Nil
    override #[protected]# def picklerPhases: List[List[Phase]] = Nil
    override #[protected]# def transformPhases: List[List[Phase]] = Nil
    override #[protected]# def backendPhases: List[List[Phase]] = List(new DecompilationPrinter) :: #[ Print all loaded classes ]# Nil
