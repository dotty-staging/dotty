# package dotty.tools.dotc.coverage
from .org.junit import Test
from .org.junit.Assert import *
from java.io import StringWriter

class SerializerTests:
    @Test def basicStatementRoundtrips(): Unit =
        assertRoundtrips:
            Statement(
                location = Location(packageName = "my.package", className = "MyClass", fullClassName = "my.package.MyClass", classType = "Class", methodName = "meth", sourcePath = "somewhere.scala"),
                id = 1,
                start = 10,
                end = 20,
                line = 2,
                desc = "desc",
                symbolName = "sym",
                treeName = "tree",
                branch = False,
                ignored = True
            )

    @Test def statementWithCharsNeedingEscapeRoundtrips(): Unit =
        assertRoundtrips:
            Statement(
                location = Location(packageName = "my\npackage\\ with a weird\fname", className = "My\rClass", fullClassName = "my\npackage\\ with a weird\fname.My\rClass", classType = "Class", methodName = "meth\tod", sourcePath = "/tmp/\nsomewhere\\.scala"),
                id = 123,
                start = 456,
                end = 789,
                line = 321,
                desc = "desc\r\nxxx",
                symbolName = "sym\nbo\\l",
                treeName = "$tree",
                branch = True
            )

    private def assertRoundtrips(stmt: Statement): Unit =
        cov = new Coverage
        cov.addStatement(stmt)
        writer = new StringWriter
        Serializer.serialize(cov, writer)
        result = Serializer.deserialize(writer.toString.split(c'\n').iterator)
        assertEquals(1, result.statements.size)
        assertEquals(stmt, result.statements.head)
