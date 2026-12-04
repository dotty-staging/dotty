# package dotty.tools.backend.sjs
from .dotty.tools.dotc.core import *
from .Contexts import *
from .Phases import *

open class GenSJSIR extends Phase:
    """ Generates Scala.js IR files for the compilation unit."""
    override open def phaseName: String = GenSJSIR.name
    override open def description: String = GenSJSIR.description
    override open def isEnabled(using Context): Boolean = ctx.settings.scalajs.value

    override open def isRunnable(using Context): Boolean =
        super.isRunnable and not ctx.usedBestEffortTasty

    override #[protected]# open def run(using Context): Unit = (new JSCodeGen).run()

object GenSJSIR:
    val name: String = "genSJSIR"
    val description: String = "generate .sjsir files for Scala.js"
