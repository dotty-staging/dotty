# package dotty.tools.debug
from .com.sun.jdi import Location
from .dotty.tools.io import JPath
from .dotty.tools.utils import readLines
from scala.annotation import tailrec

private[debug] case class DebugStepException(message: String, location: CheckFileLocation) extends Exception
""" When a DebugStepAssert fails it throws a DebugStepException"""
