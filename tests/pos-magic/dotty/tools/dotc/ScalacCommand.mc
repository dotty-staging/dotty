# package dotty.tools.dotc
from .config.Properties import *
from .config import CompilerCommand

object ScalacCommand extends CompilerCommand:
    override def cmdName: String = "scalac"
    override def versionMsg: String = s"Scala compiler {versionString} -- {copyrightString}"
    override def ifErrorsMsg: String = "  scalac -help  gives more information"
