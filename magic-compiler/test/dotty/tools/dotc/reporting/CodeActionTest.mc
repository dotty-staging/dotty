# package dotty.tools.dotc.reporting
from .dotty.tools import DottyTest
from .dotty.tools.dotc.util import SourceFile
from .dotty.tools.dotc.core.Contexts import *
from scala.runtime.Scala3RunTime import assertFailed
from .org.junit.Assert import *
from .org.junit import Test

class CodeActionTest extends DottyTest:
    """ This is a test suite that is meant to test the actions attached to the
       diagnostic for a given code snippet.
    """
    @Test def convertToFunctionValue =
        checkCodeAction(
            "|object Test:\n         |  def x: Int = 3\n         |  val test = x _\n         |".stripMargin,
            "Rewrite to function value",
            "|object Test:\n         |  def x: Int = 3\n         |  val test = (() => x)\n         |".stripMargin
        )

    @Test def insertBracesForEmptyArgument =
        checkCodeAction(
            "|object Test:\n         |  def foo(): Unit = ()\n         |  val x = foo\n         |".stripMargin,
            "Insert ()",
            "|object Test:\n         |  def foo(): Unit = ()\n         |  val x = foo()\n         |".stripMargin
        )

    # TODO look into trying to remove the extra space that is left behind
    @Test def removeRepeatModifier =
        checkCodeAction(
            "|final final class Test\n         |".stripMargin,
            "Remove repeated modifier: \"final\"",
            "|final  class Test\n         |".stripMargin
        )

    @Test def addUsingClause =
        checkCodeAction(
            "|object Test:\n         |  def foo(implicit a: Int) = a\n         |  foo(123)\n         |".stripMargin,
            "Add `using` clause",
            "|object Test:\n         |  def foo(implicit a: Int) = a\n         |  foo(using 123)\n         |".stripMargin
        )

    @Test def insertMissingCases =
        checkCodeAction(
            code = "|enum Tree:\n           |  case Node(l: Tree, r: Tree)\n           |  case Leaf(v: String)\n           |\n           |object Test:\n           |  def foo(tree: Tree) = tree match {\n           |    case Tree.Node(_, _) => ???\n           |  }\n           |".stripMargin,
            title = "Insert missing cases (1)",
            expected = "|enum Tree:\n           |  case Node(l: Tree, r: Tree)\n           |  case Leaf(v: String)\n           |\n           |object Test:\n           |  def foo(tree: Tree) = tree match {\n           |    case Tree.Node(_, _) => ???\n           |    case Tree.Leaf(_) => ???\n           |  }\n           |".stripMargin,
            afterPhase = "patternMatcher"
        )

    @Test def insertMissingCasesForUnionStringType =
        checkCodeAction(
            code = "object Test:\n           |  def foo(text: \"Alice\" | \"Bob\") = text match {\n           |    case \"Alice\" => ???\n           |  }\n           |".stripMargin,
            title = "Insert missing cases (1)",
            expected = "object Test:\n           |  def foo(text: \"Alice\" | \"Bob\") = text match {\n           |    case \"Alice\" => ???\n           |    case \"Bob\" => ???\n           |  }\n           |".stripMargin,
            afterPhase = "patternMatcher"
        )

    @Test def insertMissingCasesForUnionIntType =
        checkCodeAction(
            code = "object Test:\n           |  def foo(text: 1 | 2) = text match {\n           |    case 2 => ???\n           |  }\n           |".stripMargin,
            title = "Insert missing cases (1)",
            expected = "object Test:\n           |  def foo(text: 1 | 2) = text match {\n           |    case 2 => ???\n           |    case 1 => ???\n           |  }\n           |".stripMargin,
            afterPhase = "patternMatcher"
        )

    @Test def insertMissingCasesUsingBracelessSyntax =
        checkCodeAction(
            code = "object Test:\n           |  def foo(text: 1 | 2) = text match\n           |    case 2 => ???\n           |".stripMargin,
            title = "Insert missing cases (1)",
            expected = "object Test:\n           |  def foo(text: 1 | 2) = text match\n           |    case 2 => ???\n           |    case 1 => ???\n           |".stripMargin,
            afterPhase = "patternMatcher"
        )

    @Test def removeNN =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "|val s: String|Null = \"foo\".nn\n           |".stripMargin,
            title = "Remove unnecessary .nn",
            expected = "|val s: String|Null = \"foo\"\n           |".stripMargin,
            ctxx = ctxx
        )

    @Test def removeNN2 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "val s: String|Null = null.nn\n           |".stripMargin,
            title = "Remove unnecessary .nn",
            expected = "val s: String|Null = null\n           |".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN1 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "val s: String|Null = ???\n          | val t: String = s".stripMargin,
            title = "Add .nn",
            expected = "val s: String|Null = ???\n          | val t: String = s.nn".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN2 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "implicit class infixOpTest(val s1: String) extends AnyVal {\n          |  def q(s2: String): String | Null = null\n          |}\n          | val s: String = ???\n          | val t: String = s q s".stripMargin,
            title = "Add .nn",
            expected = "implicit class infixOpTest(val s1: String) extends AnyVal {\n          |  def q(s2: String): String | Null = null\n          |}\n          | val s: String = ???\n          | val t: String = (s q s).nn".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN3 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "implicit class infixOpTest(val s1: String) extends AnyVal {\n          |  def q(s2: String, s3: String): String | Null = null\n          |}\n          | val s: String = ???\n          | val t: String = s q (s, s)".stripMargin,
            title = "Add .nn",
            expected = "implicit class infixOpTest(val s1: String) extends AnyVal {\n          |  def q(s2: String, s3: String): String | Null = null\n          |}\n          | val s: String = ???\n          | val t: String = (s q (s, s)).nn".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN4 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "implicit class infixOpTest(val s1: String) extends AnyVal {\n          |  def q(s2: String, s3: String): String | Null = null\n          |}\n          | val s: String = ???\n          | val t: String = s.q(s, s)".stripMargin,
            title = "Add .nn",
            expected = "implicit class infixOpTest(val s1: String) extends AnyVal {\n          |  def q(s2: String, s3: String): String | Null = null\n          |}\n          | val s: String = ???\n          | val t: String = s.q(s, s).nn".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN5 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "val s: String | Null = ???\n          |val t: String = s match {\n          | case _: String => \"foo\"\n          | case _ => s\n          |}".stripMargin,
            title = "Add .nn",
            expected = "val s: String | Null = ???\n          |val t: String = s match {\n          | case _: String => \"foo\"\n          | case _ => s.nn\n          |}".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN6 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "val s: String | Null = ???\n          |val t: String = if (s != null) \"foo\" else s".stripMargin,
            title = "Add .nn",
            expected = "val s: String | Null = ???\n          |val t: String = if (s != null) \"foo\" else s.nn".stripMargin,
            ctxx = ctxx
        )

    @Test def addNN7 =
        ctxx = newContext
        ctxx.setSetting(ctxx.settings.YexplicitNulls, True)
        checkCodeAction(
            code = "given ctx: String | Null = null\n          |def f(using c: String): String = c\n          |val s: String = f(using ctx)".stripMargin,
            title = "Add .nn",
            expected = "given ctx: String | Null = null\n          |def f(using c: String): String = c\n          |val s: String = f(using ctx.nn)".stripMargin,
            ctxx = ctxx
        )

    @Test def insertMissingSingleMethodToNonEmptyClass =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal {\n          |  def bbb = 2\n          |}\n          |".stripMargin,
            title = "Add missing methods",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal {\n          |  def bbb = 2\n          |  def name: String = ???\n          |}\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def insertMissingMethodsFromMultipleSources =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |trait Car {\n          |  def wheels: Int\n          |}\n          |class Dog extends Animal with Car {\n          |}\n          |".stripMargin,
            title = "Add missing methods",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |trait Car {\n          |  def wheels: Int\n          |}\n          |class Dog extends Animal with Car {\n          |  def name: String = ???\n          |  def wheels: Int = ???\n          |}\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def insertMissingMethodIntoEmptyClassWithBrackets =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal {}\n          |".stripMargin,
            title = "Add missing methods",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal {\n          |  def name: String = ???\n          |}\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def insertMissingMethodIntoEmptyClassWithoutBrackets =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal\n          |".stripMargin,
            title = "Add missing methods",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal {\n          |  def name: String = ???\n          |}\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def insertMissingMethodIntoNonEmptyClassWithBraclessSyntax =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal:\n          |  def bbb = 2\n          |".stripMargin,
            title = "Add missing methods",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal:\n          |  def bbb = 2\n          |  def name: String = ???\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def insertMissingMethodsIntoMultilineClassDefinition =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |trait Car {\n          |  def wheels: Int\n          |}\n          |class Dog extends Animal \n          |               with Car {\n          |}\n          |".stripMargin,
            title = "Add missing methods",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |trait Car {\n          |  def wheels: Int\n          |}\n          |class Dog extends Animal \n          |               with Car {\n          |  def name: String = ???\n          |  def wheels: Int = ???\n          |}\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def makeClassAbstract =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |class Dog extends Animal\n          |".stripMargin,
            title = "Make `Dog` abstract",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |abstract class Dog extends Animal\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def makeClassAbstractKeepsModifiers =
        checkCodeAction(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |sealed class Dog extends Animal\n          |".stripMargin,
            title = "Make `Dog` abstract",
            expected = "trait Animal {\n          |  def name: String\n          |}\n          |abstract sealed class Dog extends Animal\n          |".stripMargin,
            afterPhase = "erasure"
        )

    @Test def noMakeAbstractForCaseClass =
        assertNoActionWithTitle(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |case class Dog() extends Animal\n          |".stripMargin,
            title = "Make `Dog` abstract",
            afterPhase = "erasure"
        )

    @Test def noMakeAbstractForFinalClass =
        assertNoActionWithTitle(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |final class Dog extends Animal\n          |".stripMargin,
            title = "Make `Dog` abstract",
            afterPhase = "erasure"
        )

    @Test def noMakeAbstractForObject =
        assertNoActionWithTitle(
            code = "trait Animal {\n          |  def name: String\n          |}\n          |object Dog extends Animal\n          |".stripMargin,
            title = "Make `Dog$` abstract",
            afterPhase = "erasure"
        )

    # Make sure we're not using the default reporter, which is the ConsoleReporter,
    # meaning they will get reported in the test run and that's it.
    private def newContext =
        rep =
            class _anonymous_ extends StoreReporter(None), UniqueMessagePositions, HideNonSensicalMessages
            _anonymous_()

        initialCtx.setReporter(rep).withoutColors

    private def checkCodeAction(code: String, title: String, expected: String, afterPhase: String = "typer", ctxx: Context = newContext) =
        ctx := ctxx
        runCtx = checkCompile(afterPhase, code)((_, _) => ())
        diagnostics = runCtx.reporter.removeBufferedMessages
        assertEquals("Expected exactly one diagnostic", 1, diagnostics.size)
        diagnostic = diagnostics.head
        actions = diagnostic.msg.actions.toList

        action =
            actions.find(_.title == title).getOrElse:
                assertFailed:
                    s"Expected an action titled '{title}', but found: " + (if actions.isEmpty: "none" else: actions.map(a => s"'{a.title}'").mkString(", "))

        patches = action.patches.toList
        if patches.nonEmpty:
            patches.reduceLeft: (p1, p2) =>
                assert(p1.srcPos.span.end <= p2.srcPos.span.start, s"overlapping patches {p1} and {p2}")
                p2
        else: assertFailed("Expected a patch attatched to this action, but it was empty")

        result =
            patches.reverse.foldLeft(code): (newCode, patch) =>
                start = newCode.substring(0, patch.srcPos.start)
                ending = newCode.substring(patch.srcPos.end, newCode.length)
                start + patch.replacement + ending

        assertEquals(expected, result)

    private def assertNoActionWithTitle(code: String, title: String, afterPhase: String = "typer", ctxx: Context = newContext) =
        ctx := ctxx
        runCtx = checkCompile(afterPhase, code)((_, _) => ())
        diagnostics = runCtx.reporter.removeBufferedMessages
        assertEquals("Expected exactly one diagnostic", 1, diagnostics.size)
        actions = diagnostics.head.msg.actions.toList
        assert(
            not actions.exists(_.title == title),
            s"Did not expect action '{title}', but it was offered. Found: {actions.map(_.title).mkString(", ")}"
        )
