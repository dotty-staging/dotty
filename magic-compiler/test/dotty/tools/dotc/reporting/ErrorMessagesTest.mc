# package dotty.tools
# package dotc
# package reporting
from .core.Contexts import Context
from .org.junit.Assert import *

trait ErrorMessagesTest extends DottyTest:
    #[protected]# def newContext =
        rep =
            class _anonymous_ extends StoreReporter(None), UniqueMessagePositions, HideNonSensicalMessages
            _anonymous_()

        initialCtx.setReporter(rep).withoutColors

    class Report(messages: List[Message], ictx: Context):
        def expect(f: (Context, List[Message]) => Unit): Unit = f(ictx, messages)
        def expectNoErrors: Unit = assert(self.isInstanceOf[EmptyReport], "errors found when not expected")

    class EmptyReport extends Report(Nil, newContext):
        override def expect(f: (Context, List[Message]) => Unit) =
            fail:
                "|\n              |Couldn't capture errors from compiled sources, this can happen if\n              |there are no errors or the compiler crashes.".stripMargin

    def checkMessagesAfter(checkAfterPhase: String)(source: String): Report =
        ctx := newContext
        runCtx = checkCompile(checkAfterPhase, source)((_, _) => ())
        if (not runCtx.reporter.hasErrors): new EmptyReport
        else:
            rep = runCtx.reporter.asInstanceOf[StoreReporter]
            msgs = rep.removeBufferedMessages.map(_.msg).reverse
            new Report(msgs, runCtx)

    def assertMessageCount(expected: Int, messages: List[Message]): Unit =
        assertEquals(messages.mkString, expected, messages.length)
