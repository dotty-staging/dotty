# package dotty.tools.dotc
# package coverage
from scala.collection import mutable

open class Coverage:
    """ Holds a list of statements to include in the coverage reports."""
    private val statementsById = new mutable.LongMap[Statement](256)
    private var _nextStatementId: Int := 0
    open def nextStatementId(): Int = _nextStatementId
    open def setNextStatementId(id: Int): Unit = _nextStatementId := id
    open def statements: Iterable[Statement] = statementsById.values

    open def addStatement(stmt: Statement): Unit =
        if stmt.id >= _nextStatementId: _nextStatementId := stmt.id + 1
        statementsById(stmt.id) := stmt

case class Statement(location: Location, id: Int, start: Int, end: Int, line: Int, desc: String, symbolName: String, treeName: String, branch: Boolean, ignored: Boolean = False)
"""A statement that can be invoked, and thus counted as "covered" by code coverage tools.

   @param line 1-indexed line number
"""
