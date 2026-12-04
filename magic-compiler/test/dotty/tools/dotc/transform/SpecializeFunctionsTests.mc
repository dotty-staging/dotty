# package dotty.tools
# package dotc
# package transform
from .org.junit import Test
from .dotty import DottyBytecodeTest

class SpecializeFunctionsTests extends DottyBytecodeTest:
    from scala.jdk.CollectionConverters import *

    @Test def specializeParentIntToInt =
        source =
            "\n                 |class Foo extends Function1[Int, Int] {\n                 |  def apply(i: Int) = i\n                 |}\n                 ".stripMargin

        checkBCode(source): dir =>
            applys =
                findClass("Foo", dir).methods.asScala.collect:
                    case m if m.name == "apply$mcII$sp": m
                    case m if m.name == "apply": m
                .map(_.name).toList

            # there should be two "apply", one generic and the one overwritten and
            # then the specialized one
            assert(
                applys.length == 3,
                s"Wrong number of specialized applys, actual length: {applys.length} {applys}"
            )
            assert(applys.contains("apply"), "Foo did not contain `apply` forwarder method")
            assert(applys.contains("apply$mcII$sp"), "Foo did not contain specialized apply")
            # It's not essential they are in this particular order,
            # but they should be in deterministic order
            assert(applys == List("apply", "apply$mcII$sp", "apply"))

    @Test def specializeFunction2Applys =
        source =
            "|class Func2 extends Function2[Int, Int, Int] {\n         |    def apply(i: Int, j: Int): Int = i + j\n         |}".stripMargin

        checkBCode(source): dir =>
            apps =
                findClass("Func2", dir).methods.asScala.collect:
                    case m if m.name == "apply": m
                    case m if m.name == "apply$mcIII$sp":
                        assert(not hasInvokeStatic(m), s"{m.name} should not call super specialized method")
                        m
                    case m if m.name.startsWith("apply"): m
                .map(_.name).toList

            assert(
                apps.length == 56,
                s"Wrong number of specialized applys, actual length: {apps.length} - {apps}"
            )
            assert(apps.contains("apply"), "Func2 did not contain `apply` forwarder method")
            assert(apps.contains("apply$mcIII$sp"), "Func2 did not contain specialized apply")
            # It's not essential they are in this particular order,
            # but they should be in some deterministic order:
            assert(
                apps == List("apply$mcVII$sp", "apply$mcVIJ$sp", "apply$mcVID$sp", "apply$mcVJI$sp", "apply$mcVJJ$sp", "apply$mcVJD$sp", "apply$mcVDI$sp", "apply$mcVDJ$sp", "apply$mcVDD$sp", "apply$mcZII$sp", "apply$mcZIJ$sp", "apply$mcZID$sp", "apply$mcZJI$sp", "apply$mcZJJ$sp", "apply$mcZJD$sp", "apply$mcZDI$sp", "apply$mcZDJ$sp", "apply$mcZDD$sp", "apply$mcIIJ$sp", "apply$mcIID$sp", "apply$mcIJI$sp", "apply$mcIJJ$sp", "apply$mcIJD$sp", "apply$mcIDI$sp", "apply$mcIDJ$sp", "apply$mcIDD$sp", "apply$mcFII$sp", "apply$mcFIJ$sp", "apply$mcFID$sp", "apply$mcFJI$sp", "apply$mcFJJ$sp", "apply$mcFJD$sp", "apply$mcFDI$sp", "apply$mcFDJ$sp", "apply$mcFDD$sp", "apply$mcJII$sp", "apply$mcJIJ$sp", "apply$mcJID$sp", "apply$mcJJI$sp", "apply$mcJJJ$sp", "apply$mcJJD$sp", "apply$mcJDI$sp", "apply$mcJDJ$sp", "apply$mcJDD$sp", "apply$mcDII$sp", "apply$mcDIJ$sp", "apply$mcDID$sp", "apply$mcDJI$sp", "apply$mcDJJ$sp", "apply$mcDJD$sp", "apply$mcDDI$sp", "apply$mcDDJ$sp", "apply$mcDDD$sp", "apply", "apply$mcIII$sp", "apply"),
                s"Apply methods were not in the expected order: {apps}"
            )

    @Test def notSpecializeAbstractMethod =
        source =
            "|trait Vector extends (Int=>Int) {\n         |  override def apply(i: Int): Int\n         |}".stripMargin

        checkBCode(source): dir =>
            apps =
                findClass("Vector", dir).methods.asScala.collect:
                    case m if m.name == "apply$mcII$sp": m
                    case m if m.name == "apply": m
                .map(_.name).toList

            assert(
                apps.length == 1,
                s"Wrong number of specialized applys, actual length: {apps.length} - {apps}"
            )

    @Test def noBoxingSpecFunction0 =
        witness val source: String =
            "|class Test {\n         |  class Func0 extends Function0[Int] {\n         |    def apply() = 1337\n         |  }\n         |\n         |  (new Func0: Function0[Int])()\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def boxingFunction1 =
        witness val source: String =
            "|class Test {\n         |  class Func1 extends Function1[Char, Int] {\n         |    def apply(c: Char) = c.toInt\n         |  }\n         |\n         |  (new Func1: Function1[Char, Int])('c')\n         |}".stripMargin

        # No specialization for Function1[Char, Int]
        checkBCode(source)(dir => assertBoxing("<init>", findClass("Test", dir).methods))

    @Test def noBoxingSpecFunction1 =
        witness val source: String =
            "|class Test {\n         |  class Func1 extends Function1[Int, Int] {\n         |    def apply(i: Int) = i + 1\n         |  }\n         |\n         |  (new Func1: Function1[Int, Int])(1)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def noBoxingSpecFunction2 =
        witness val source: String =
            "|class Test {\n         |  class Func2 extends Function2[Int, Int, Int] {\n         |    def apply(i: Int, j: Int) = i + j\n         |  }\n         |\n         |  (new Func2: Function2[Int, Int, Int])(1300, 37)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def boxingFunction2 =
        witness val source: String =
            "|class Test {\n         |  class Func2 extends Function2[Char, Char, Char] {\n         |    def apply(c1: Char, c2: Char) = c1\n         |  }\n         |\n         |  (new Func2: Function2[Char, Char, Char])('c', 'd')\n         |}".stripMargin

        # No specialization for Function2[Char, Char, Char]
        checkBCode(source)(dir => assertBoxing("<init>", findClass("Test", dir).methods))

    @Test def multipleParentsNoBoxing =
        witness val source: String =
            "|class Test {\n         |  class Func01 extends Function0[Int] with Function1[Int, Int] {\n         |    def apply(): Int = 0\n         |    def apply(x: Int): Int = x\n         |  }\n         |  (new Func01: Function0[Int])()\n         |  (new Func01: Function1[Int, Int])(1)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def multipleLevelInheritanceNoBoxing =
        witness val source: String =
            "|class Test {\n         |  class Func1[T](fn: T => Int) extends Function1[T, Int] {\n         |    def apply(x: T): Int = fn(x)\n         |  }\n         |  class Fn extends Func1(identity[Int])\n         |  (new Fn: Function1[Int, Int])(123)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def lambdaNoBoxing1 =
        witness val source: String =
            "|class Test {\n         |  val fn = (x: Int) => x + 1\n         |  fn(2)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def lambdaNoBoxing2 =
        witness val source: String =
            "|class Test {\n         |  def fn[T, U, V](op0: T => U, op1: U => V): T => V = (x: T) => op1(op0(x))\n         |  val f0: Int => Double = _.toDouble\n         |  val f1: Double => Int = _.toInt\n         |  val id = fn(f0, f1)\n         |  id(2)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("<init>", findClass("Test", dir).methods))

    @Test def classWithFieldBoxing =
        witness val source: String =
            "|class Test {\n         |  class Func0[T](x: T) extends Function0[T] {\n         |    def apply(): T = x\n         |  }\n         |  (new Func0(2): Function0[Int])()\n         |}".stripMargin

        # Boxing happens because of the field of `Func0`.
        checkBCode(source)(dir => assertBoxing("<init>", findClass("Test", dir).methods))

    @Test def passByNameNoBoxing =
        witness val source: String =
            "|class Test {\n         |  def fn(x: => Int): Int = x\n         |  fn(2)\n         |}".stripMargin

        checkBCode(source)(dir => assertNoBoxing("fn", findClass("Test", dir).methods))
