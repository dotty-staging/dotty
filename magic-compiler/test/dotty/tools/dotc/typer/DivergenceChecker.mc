# package dotty.tools.dotc.typer
from .dotty.tools import DottyTest
from .dotty.tools.dotc.core.Contexts import *
from .org.junit import Test
from .org.junit.Assert import assertTrue, fail

class DivergenceCheckerTests extends DottyTest:
    @Test def testCoveringSet: Unit =
        source = "\n      |class A\n      |class B extends A\n    ".stripMargin

        types =
            List(
                "A",
                "B",
                "List[?]",
                "List[Int]",
                "List[AnyRef]",
                "List[String]",
                "List[List[(A, B)]]",
                "List[List[(A, B) { type Baz = Int }]] { type Foo = A }"
            )

        elements = List("A", "B", "Nothing", "Object", "String", "Tuple2[?, ?]", "Int", "List[?]")
        checkTypes(source, List(types, elements)):
            case (List(tpes, elements0), context):
                witness val given_Context: Context = context
                val List(a, b, n, o, s, t2, i, l) = elements0.map(_.typeConstructor)

                expectedCoveringSets =
                    List(Set(a), Set(b), Set(l), Set(l, i), Set(l, o), Set(l, s), Set(l, t2, a, b), Set(l, t2, a, b, i)).map:
                        _.map(_.dealias.typeSymbol)

                expectedSizes = List(0, 0, 1, 1, 1, 1, 4, 6)
                tpes.lazyZip(expectedSizes).lazyZip(expectedCoveringSets).foreach:
                    case (tpe, expectedSize, expectedCoveringSet):
                        size = tpe.typeSize
                        cs = tpe.coveringSet
                        assertTrue(size == expectedSize)
                        assertTrue(cs == expectedCoveringSet)
            case _: fail
