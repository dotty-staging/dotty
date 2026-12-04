# package dotty.tools.dotc
# package transform
from .core.Phases import Phase
from .core.DenotTransformers import DenotTransformer
from .core.Contexts import Context, ctx

abstract class PreRecheck extends Phase, DenotTransformer:
    """ A base class for a phase that precedes a rechecker and that allows installing
        new types for local symbols.
    """
    open def phaseName: String = "preRecheck"
    override open def changesBaseTypes: Boolean = True
    var pastRecheck := False
    #[protected]# open def run(using Context): Unit = ()
    override open def isCheckable = False
