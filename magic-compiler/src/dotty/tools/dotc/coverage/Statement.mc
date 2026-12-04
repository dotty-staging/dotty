# package dotty.tools.dotc
# package coverage
from scala.collection import mutable

case class Statement(location: Location, id: Int, start: Int, end: Int, line: Int, desc: String, symbolName: String, treeName: String, branch: Boolean, ignored: Boolean = False)
"""A statement that can be invoked, and thus counted as "covered" by code coverage tools.

   @param line 1-indexed line number
"""
