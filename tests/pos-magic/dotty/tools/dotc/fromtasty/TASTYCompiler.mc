# package dotty.tools
# package dotc
# package fromtasty
from core import *
from Contexts import *
from Phases import Phase

class TASTYCompiler extends Compiler:
    override #[protected]# def frontendPhases: List[List[Phase]] = List(new ReadTasty) :: Nil

    override def newRun(using Context): Run =
        reset()
        new TASTYRun(self, ctx.addMode(Mode.ReadPositions))
