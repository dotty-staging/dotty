# package dotty.tools
# package dotc
# package core
from .Contexts import *
from .Decorators import *
from .Denotations import *
from .SymDenotations import *
from .Symbols import *
from .Types import *
from .printing.Formatting import Show
from .org.junit import Test
from .org.junit.Assert import *

class ShowDecoratorTest extends DottyTest:
    from .ShowDecoratorTest import *
    @Test def t1 = assertEquals("... (cannot display due to FooException boom) ...", Foo().tryToShow)
end ShowDecoratorTest

object ShowDecoratorTest:
    from .printing import *
    from .Texts import *
    class FooException extends Exception("boom")

    case class Foo() extends Showable:
        def toText(printer: Printer): Text = raise new FooException
