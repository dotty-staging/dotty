# package dotty.tools.debug
from .com.sun.jdi import Location
from .dotty.tools.io import JPath
from .dotty.tools.utils import readLines
from scala.annotation import tailrec

private[debug] case class CheckFileLocation(checkFile: JPath, line: Int):
    """ A location in the check file"""
    override def toString: String = s"{checkFile}:{line}"
