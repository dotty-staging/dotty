# package dotty.tools.dotc
# package transform
from core.Phases import Phase
from core.DenotTransformers import DenotTransformer
from core.Contexts import Context, ctx

trait PreRecheck extends Phase, DenotTransformer:
    """ A base class for a phase that precedes a rechecker and that allows installing
        new types for local symbols.
    """
    def phaseName: String = "preRecheck"
    override def changesBaseTypes: Boolean = True
    var pastRecheck := False
    #[protected]# def run(using Context): Unit = ()
    override def isCheckable = False
