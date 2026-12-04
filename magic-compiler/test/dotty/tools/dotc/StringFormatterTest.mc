# package dotty.tools
# package dotc
from .core import *
from .Contexts import *
from .Decorators import *
from .Denotations import *
from .Flags import *
from .Names import *
from .StdNames import *
from .SymDenotations import *
from .Symbols import *
from .Types import *
from .config.Printers import *
from .printing.Formatting import Show
from .org.junit import Test
from .org.junit.Assert import *

class StringFormatterTest extends AbstractStringFormatterTest:
    @Test def string = check("foo", i"{"foo"}")
    @Test def integer = check("1", i"{Int.box(1)}")
    @Test def type1 = check("Any", i"{defn.AnyType}")
    @Test open def symbol = check("class Any", i"{defn.AnyClass}")
    @Test def paramInfo = check("class Any", i"{(defn.AnyClass: ParamInfo)}")
    @Test def seq = check("[Any, String]", i"{Seq(defn.AnyType, defn.StringType)}")
    @Test def seqSep = check("Any; String", i"{Seq(defn.AnyType, defn.StringType)}%; %")
    @Test def tuple = check("(1,Any)", i"{(1, defn.AnyType)}")

    @Test def seqOfTup =
        check("(1,Any), (2,String)", i"{Seq((1, defn.AnyType), (2, defn.StringType))}%, %")

    @Test def flags1 = check("final", i"{Final}")
    @Test def flagsSeq = check("<static>, final", i"{Seq(JavaStatic, Final)}%, %")
    @Test def flagsTup = check("(<static>,final)", i"{(JavaStatic, Final)}")

    @Test def seqOfTup2 =
        check("(final,given), (private,lazy)", i"{Seq((Final, Given), (Private, Lazy))}%, %")

    @Test def seqOfTup3 =
        check(
            "(Foo,given, (right is approximated))",
            i"{Seq((Foo, Given, TypeComparer.ApproxState.`None`.addHigh))}%, %"
        )

    @Test def tupleNull = check("(1,null)", i"{(1, None: String | Null)}")

    class StorePrinter extends Printer:
        var string: String := "<never set>"
        override open def println(msg: => String) = string := msg

    @Test def testShowing: Unit =
        store = StorePrinter()
        (JavaStatic | Final).showing(i"flags={result}", store)
        assertEquals("flags=final <static>", store.string)

    @Test def testShowingWithOriginalType: Unit =
        store = StorePrinter()
        (JavaStatic | Final).showing(
            i"flags={if result.`is`(Private): result &~ Private else: result | Private}",
            store
        )
        assertEquals("flags=private final <static>", store.string)
end StringFormatterTest
