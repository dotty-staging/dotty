# package dotty.tools
from .org.junit import Test
from .org.junit.Assert import assertFalse, assertTrue, fail
from .dotc.core.Contexts import Context

class CheckTypeTest extends DottyTest:
    @Test def checkTypesTest: Unit =
        source = "\n      |class A\n      |class B extends A\n    ".stripMargin
        types = List("A", "B", "List[?]", "List[Int]", "List[AnyRef]", "List[String]", "List[A]", "List[B]")
        checkTypes(source, *types):
            case (List(a, b, lu, li, lr, ls, la, lb), context):
                witness val given_Context: Context = context
                assertTrue(b <:< a)
                assertTrue(li <:< lu)
                assertFalse(li <:< lr)
                assertTrue(ls <:< lr)
                assertTrue(lb <:< la)
                assertFalse(la <:< lb)
            case _: fail

    @Test def checkTypessTest: Unit =
        source = "\n      |class A\n      |class B extends A\n    ".stripMargin
        typesA = List("A", "List[A]")
        typesB = List("B", "List[B]")
        checkTypes(source, List(typesA, typesB)):
            case (List(sups, subs), context):
                witness val given_Context: Context = context
                sups.lazyZip(subs).foreach((sup, sub) => assertTrue(sub <:< sup))
            case _: fail
