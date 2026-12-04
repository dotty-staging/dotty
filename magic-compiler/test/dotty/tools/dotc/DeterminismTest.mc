# package dotty.tools.dotc
from java.nio.charset import StandardCharsets
from java.nio.file import Files, Path, StandardCopyOption
from javax.tools import DiagnosticCollector, JavaFileObject, ToolProvider
from scala.jdk.CollectionConverters import *
from scala.util.control import NonFatal
from .org.junit import Ignore, Test
from .org.junit.Assert import *
from .dotty.tools.compilerSupport import deleteDirectory
from .dotty.tools.vulpix import TestConfiguration

class DeterminismTest:
    """ Tests that the compiler produces byte-for-byte identical class files and
        TASTy when the same sources are compiled in a different order, or when
        subsets are recompiled separately against the class files of a previous
        run.

        Ported from Scala 2's `scala.tools.nsc.DeterminismTest`, part of the
        reproducible-builds work tracked in scala/scala-dev#405 and, for Scala 3,
        in scala/scala3#7661.

        Known limitation: all compilations run in-process in one JVM, which shares
        the JVM-global name-interning table (`Names.nameTable`) between the
        reference compile and every recompile. `SimpleName.hashCode` is the name's
        offset in that table, so hash-ordered iteration over names is identical
        for all compiles in this JVM even when two separate `scalac` invocations
        (fresh tables, different interning order) would diverge. Cross-JVM
        run-to-run non-determinism as reported in scala/scala3#22181 therefore
        cannot be caught here; it would need a harness that forks compiler JVMs.
    """
    private val tester = new DeterminismTester
    from .tester import source, test

    @Test def testSameSourcesTwice(): Unit =
        # Recompiling identical sources over a previous output must be a no-op,
        # also for a single larger file (scala/scala3#22181).
        sb = new StringBuilder("package demo\n\nclass Big {\n")
        for i in 1 `to` 100:
            sb ++= s"|  def m{i}(x: Int): Any = {{\n                 |    def local(y: Int) = y + {i}\n                 |    val fn = (z: Int) => local(z)\n                 |    ({i % 7}: Any) match {{\n                 |      case n: Int if n > 3 => Some(fn(n)).map(v => v + x)\n                 |      case _ => None\n                 |    }}\n                 |  }}\n                 |".stripMargin
        sb ++= "}\n"
        def code = List(source("big.scala", sb.toString))
        test(List(code))

    @Test def testLambdaLift(): Unit =
        def code =
            List(
                source("a.scala", "package demo\n          |\n          |class a {\n          |  def x = {\n          |    def local = \"x\"\n          |  }\n          |  def y = {\n          |    def local = \"y\"\n          |  }\n          |}\n          |".stripMargin),
                source("b.scala", "package demo\n          |\n          |class b {\n          |  def test(): Unit = {\n          |    new a().y\n          |  }\n          |}\n          |".stripMargin)
            )

        test(List(code))

    @Test def testTyperFreshName(): Unit =
        def code =
            List(
                source("a.scala", "package demo\n          |\n          |class a {\n          |  def x = {\n          |    { case x if \"\".isEmpty => \"\" }: PartialFunction[Any, Any]\n          |  }\n          |  def y = {\n          |    { case x if \"\".isEmpty => \"\" }: PartialFunction[Any, Any]\n          |  }\n          |}\n          |".stripMargin),
                source("b.scala", "package demo\n          |\n          |class b {\n          |  def test(): Unit = {\n          |    new a().y\n          |  }\n          |}\n          |".stripMargin)
            )

        test(List(code))

    @Test def testInlineFreshName(): Unit =
        """ Scala 3 analog of Scala 2's `testMacroFreshName`: inline expansion
            introduces compiler-generated bindings at each call site.
        """
        inlineCode =
            source(
                "m.scala",
                "package demo\n        |\n        |object M {\n        |  inline def m(inline cond: Boolean)(x: => Int): Int = {\n        |    val tmp = if cond then x + x else 0\n        |    tmp\n        |  }\n        |}\n        |".stripMargin
            )

        def code =
            List(
                source("a.scala", "package demo\n          |\n          |class a {\n          |  def test: Int = M.m(true)(1) + M.m(false)(2)\n          |}\n          |".stripMargin),
                source("b.scala", "package demo\n          |\n          |class b {\n          |  def test: Int = M.m(true)(3)\n          |}\n          |".stripMargin)
            )

        test(List(List(inlineCode), code))

    @Test def testRefinementTypeOverride(): Unit =
        def code =
            List(
                source("a.scala", "class Global\n          |trait Analyzer extends StdAttachments {\n          |  val global: Global\n          |}\n          |trait Context {\n          |  val universe: Global\n          |}\n          |\n          |trait StdAttachments {\n          |  self: Analyzer =>\n          |\n          |  type UnaffiliatedMacroContext = Context\n          |  type MacroContext = UnaffiliatedMacroContext { val universe: self.global.type }\n          |}\n          |".stripMargin),
                source("b.scala", "class Macros {\n          |  self: Analyzer =>\n          |  def foo = List.apply[MacroContext]()\n          |}\n          |".stripMargin)
            )

        test(List(code))

    @Test def testAnnotations1(): Unit =
        def code =
            List(
                source("a.scala", "class Annot1(s: String) extends scala.annotation.StaticAnnotation\n          |class Annot2(s: Class[?]) extends scala.annotation.StaticAnnotation\n          |".stripMargin),
                source("b.scala", "@Annot1(\"foo\")\n          |@Annot2(classOf[AnyRef])\n          |class Test\n          |".stripMargin)
            )

        test(List(code))

    @Test def testAnnotationsJava(): Unit =
        def code =
            List(
                source("Annot1.java", "import java.lang.annotation.*;\n          |@Retention(RetentionPolicy.RUNTIME)\n          |@Target(ElementType.TYPE)\n          |@Inherited\n          |@interface Annot1 { String value() default \"\"; }\n          |\n          |@Retention(RetentionPolicy.RUNTIME)\n          |@Target(ElementType.TYPE)\n          |@Inherited\n          |@interface Annot2 { Class value(); }\n          |".stripMargin),
                source("b.scala", "@Annot1(\"foo\") @Annot2(classOf[AnyRef]) class Test\n          |".stripMargin)
            )

        test(List(code))

    @Test def testAnnotationsJavaRepeatable(): Unit =
        javaAnnots =
            source(
                "Annot1.java",
                "import java.lang.annotation.*;\n        |@Repeatable(Annot1.Container.class)\n        |@Retention(RetentionPolicy.RUNTIME)\n        |@Target(ElementType.TYPE)\n        |@interface Annot1 { String value() default \"\";\n        |\n        |    @Retention(RetentionPolicy.RUNTIME)\n        |    @Target(ElementType.TYPE)\n        |    public static @interface Container {\n        |        Annot1[] value();\n        |    }\n        |}\n        |\n        |@Retention(RetentionPolicy.RUNTIME)\n        |@Target(ElementType.TYPE)\n        |@Inherited\n        |@interface Annot2 { Class value(); }\n        |".stripMargin
            )

        def code =
            List(
                source("dummy.scala", ""),
                source("b.scala", "@Annot1(\"foo\") @Annot2(classOf[String]) @Annot1(\"bar\") class Test\n          |".stripMargin)
            )

        test(List(javaAnnots) :: code :: Nil)

    @Test def testPackedType(): Unit =
        def code =
            List:
                source(
                    "a.scala",
                    "class C {\n          |  def foo = { object A; object B; object C; object D; object E; def bar[A](a: A) = (a, a); bar((A, B, C, D, E)) }\n          |}\n          |".stripMargin
                )

        test(List(code))

    @Test def testSyntheticModuleLocationInDecls(): Unit =
        def code =
            List(
                source("a.scala", "object A {\n          |  class C(val a: Any) extends AnyVal\n          |  implicit class I1(a: String)\n          |  implicit class IV(val a: String) extends AnyVal\n          |  case class CC()\n          |}\n          |".stripMargin),
                source("b.scala", "object B {\n          |  // Order here reversed from definition order in A\n          |  A.CC()\n          |  A.IV(\"\")\n          |  A.I1(\"\")\n          |  new A.C(\"\")\n          |}\n          |".stripMargin)
            )

        test(List(code))

    @Test def testReferenceToInnerClassMadeNonPrivate(): Unit =
        def code =
            List(
                source("t.scala", "trait T {\n          |  private class Inner\n          |  class OtherInner { new Inner } // triggers ExpandPrivate of Inner\n          |  private val v: Option[Inner] = None\n          |}\n          |".stripMargin),
                source("c.scala", "class C extends T\n")
            )

        test(List(code))

    @Test def testPackageObjectUserLand(): Unit =
        def code =
            List(
                source("package.scala", "package userland; object `package` { type Throwy = java.lang.Throwable }\n"),
                source("th.scala", "package userland; class th[T <: Throwy](cause: T = null)\n")
            )

        test(code :: Nil)

    # TODO: fix compiler determinism for this to pass
    @Ignore("TASTy differs under separate compilation (TreePickler SHAREDtype addresses), see scala/scala3#26551") @Test def testAnonymousGivens(): Unit =
        def code =
            List(
                source("a.scala", "package demo\n          |\n          |trait Show[T]\n          |object Insts {\n          |  given Show[Int] = new Show[Int] {}\n          |  given Show[String] = new Show[String] {}\n          |}\n          |".stripMargin),
                source("b.scala", "package demo\n          |\n          |object B {\n          |  val si = summon[Show[Int]](using Insts.given_Show_Int)\n          |}\n          |".stripMargin)
            )

        test(List(code))

    # TODO: fix compiler determinism for this to pass
    @Ignore("TASTy of synthesized Mirror differs under separate compilation, see scala/scala3#26551") @Test def testMirrorSynthesis(): Unit =
        def code =
            List(
                source("a.scala", "package demo\n          |\n          |case class CC(x: Int, y: String)\n          |".stripMargin),
                source("b.scala", "package demo\n          |\n          |object B {\n          |  val m = summon[scala.deriving.Mirror.Of[CC]]\n          |}\n          |".stripMargin)
            )

        test(List(code))

    @Test def testInnerClassesSignatureOnly(): Unit =
        """ A nested class referenced only from a generic signature must get its
            InnerClasses entry regardless of separate compilation and file order (#26552).
        """
        def code =
            List(
                source("a.scala", "class A {\n          |  class B\n          |}\n          |".stripMargin),
                source("d.scala", "class D {\n          |  def g: Option[A#B] = None\n          |}\n          |".stripMargin)
            )

        test(List(code))

    @Test def testInnerClassesStaticForwarder(): Unit =
        """ A static forwarder in a mirror class can carry the only signature
            reference to a nested class in the run (#26552).
        """
        def code =
            List(
                source("a.scala", "class A {\n          |  class B\n          |}\n          |".stripMargin),
                source("base.scala", "class Base {\n          |  def g: Option[A#B] = None\n          |}\n          |".stripMargin),
                source("o.scala", "object O extends Base\n          |".stripMargin)
            )

        test(List(code))

    @Test def testExportForwarders(): Unit =
        def code =
            List(
                source("a.scala", "package demo\n          |\n          |class Impl {\n          |  def f1: Int = 1\n          |  def f2: Int = 2\n          |  def f3: Int = 3\n          |  def f4: Int = 4\n          |}\n          |".stripMargin),
                source("b.scala", "package demo\n          |\n          |class Facade(impl: Impl) {\n          |  export impl.*\n          |}\n          |".stripMargin)
            )

        test(List(code))
