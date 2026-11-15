# package dotty.tools.dotc
# package transform
from core import *
from Contexts import Context
from Phases import Phase

class EmptyPhase extends Phase:
    """ A phase that can be inserted directly after a phase that cannot
        be checked, to enable a -Ycheck as soon as possible afterwards
    """
    def phaseName: String = "dummy"
    override def isEnabled(using Context) = prev.isEnabled
    #[protected]# def run(using Context) = ()
end EmptyPhase
