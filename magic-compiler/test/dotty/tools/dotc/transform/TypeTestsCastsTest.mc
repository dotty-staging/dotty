# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Decorators import *
from .Denotations import *
from .SymDenotations import *
from .Symbols import *
from .Types import *
from .Annotations import *
from .dotty.tools.dotc.util.Spans import Span
from .org.junit import Test
from .org.junit.Assert import *

class TypeTestsCastsTest extends DottyTest:
    val defn = ctx.definitions; from .defn import *
    @Test def orL = checkFound(List(StringType, LongType), OrType(LongType, StringType, False))
    @Test def orR = checkFound(List(LongType, StringType), OrType(StringType, LongType, False))

    @Test def annot =
        checkFound(
            List(StringType, LongType),
            AnnotatedType(OrType(LongType, StringType, False), Annotation(defn.UncheckedAnnot, Span(0)))
        )

    @Test def andL = checkFound(List(StringType), AndType(StringType, AnyType))
    @Test def andR = checkFound(List(StringType), AndType(AnyType, StringType))
    @Test def andX = checkFound(List(NoType), AndType(StringType, BooleanType))

    # (A | B) & C       => {(A & B), (A & C)}
    # A & (B | C)       => {(A & B), (A & C)}
    # (A | B) & (C | D) => {(A & C), (A & D), (B & C), (B & D)}
    @Test def orInAndL =
        checkFound(List(StringType, LongType), AndType(OrType(LongType, StringType, False), AnyType))

    @Test def orInAndR =
        checkFound(List(StringType, LongType), AndType(AnyType, OrType(LongType, StringType, False)))

    @Test def orInAndZ =
        # (Throwable | Exception) & (RuntimeException | Any) =
        #   Throwable & RuntimeException = RuntimeException
        #   Throwable & Any              = Throwable
        #   Exception & RuntimeException = RuntimeException
        #   Exception & Any              = Exception
        ExceptionType = defn.ExceptionClass.typeRef
        RuntimeExceptionType = defn.RuntimeExceptionClass.typeRef

        tp =
            AndType(OrType(ThrowableType, ExceptionType, False), OrType(RuntimeExceptionType, AnyType, False))

        exp = List(ExceptionType, RuntimeExceptionType, ThrowableType, RuntimeExceptionType)
        checkFound(exp, tp)

    def checkFound(found: List[Type], tp: Type) =
        expected = found.map(_.classSymbol)
        obtained = TypeTestsCasts.effectiveClassSymbols(tp)
        assertEquals(expected, obtained)
end TypeTestsCastsTest
