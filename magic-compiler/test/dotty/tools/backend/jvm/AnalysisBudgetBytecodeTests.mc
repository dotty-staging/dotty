# package dotty.tools.backend.jvm
from .dotty.AsmConverters import instructionsFromMethod
from .org.junit import Test
from .org.junit.Assert import *

trait AnalysisBudgetBytecodeTest extends OptimizationBytecodeTest:
    def budget: Int

    override open def initCtx =
        ctx = super.initCtx
        ctx.setSetting(ctx.settings.opt, True)
        ctx.setSetting(ctx.settings.YoptAnalysisBudget, budget)

    val source =
        "final class Test {\n      |  // the branches join, so the analysis has to merge (straight-line code costs no merge work)\n      |  def test(x: Int, b: Boolean): Int = { val a = if (b) java.lang.Integer.valueOf(x) else java.lang.Integer.valueOf(0); a.asInstanceOf[Int] }\n      |}\n      |".stripMargin

    def boxes: Boolean =
        var found := False
        checkBCode(source): dir =>
            meth = getMethod(loadClassNode(lookupClass(dir, "Test.class")), "test")
            found := instructionsFromMethod(meth).exists(isCall("java/lang/Integer", "valueOf"))
        found

class AnalysisBudgetDefaultTests extends AnalysisBudgetBytecodeTest:
    def budget = 10000000
    @Test def boxEliminatedWithinBudget(): Unit = assertFalse(boxes)

class AnalysisBudgetExhaustedTests extends AnalysisBudgetBytecodeTest:
    def budget = 0
    # The producer/consumer analysis gives up, so box-unbox elimination is skipped; the method is still valid.
    @Test def boxKeptWhenBudgetExhausted(): Unit = assertTrue(boxes)

class AnalysisBudgetInvariantTests:
    from .org.objectweb.asm.Opcodes import *
    from .org.objectweb.asm.tree import InsnNode, MethodNode
    from .dotty.tools.backend.jvm.analysis import AnalysisBudget

    def method(): MethodNode =
        m = new MethodNode(ACC_PUBLIC | ACC_STATIC, "f", "()V", None, None)
        m.instructions.add(new InsnNode(RETURN))
        m

    @Test def rewriteAfterAnalysisIsAllowed(): Unit =
        m = method()
        budget = AnalysisBudget(Int.MaxValue)
        budget.run(m, ()):
            budget.prodConsAnalyzer(m, "C").frameAt(m.instructions.getFirst)
            m.instructions.insert(new InsnNode(NOP))

    @Test def nestedRunFailsLoudly(): Unit =
        m = method()
        budget = AnalysisBudget(Int.MaxValue)
        e = assertThrows(classOf[AssertionError], () => budget.run(m, ())(budget.run(m, ())(())))
        assertTrue(e.getMessage, e.getMessage.contains("not reentrant"))
        budget.run(m, ())(())  # the failed nested run did not leave the budget stuck in a run

    @Test def rewriteBeforeAnalysisFailsLoudly(): Unit =
        m = method()
        budget = AnalysisBudget(Int.MaxValue)

        e =
            assertThrows(classOf[AssertionError], () =>
                budget.run(m, ()):
                    m.instructions.insert(new InsnNode(NOP))
                    budget.prodConsAnalyzer(m, "C").frameAt(m.instructions.getFirst)
            )

        assertTrue(
            e.getMessage,
            e.getMessage.contains("C.f()V was changed by an optimization before its analysis started")
        )
