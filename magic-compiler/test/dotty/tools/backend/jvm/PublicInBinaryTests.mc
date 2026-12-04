# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit import Test
from .org.objectweb.asm import *
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.Opcodes import *
from scala.jdk.CollectionConverters import *

class PublicInBinaryTests extends DottyBytecodeTest:
    from .dotty.AsmConverters import *
    private def privateOrProtectedOpcode = Opcodes.ACC_PRIVATE | Opcodes.ACC_PROTECTED

    private def checkPublicMethod(classNode: ClassNode, methodName: String, desc: String): Unit =
        method = getMethod(classNode, methodName)
        assert(method.desc == desc)
        assert((method.access & privateOrProtectedOpcode) == 0)

    private def checkPrivateMethod(classNode: ClassNode, methodName: String, desc: String): Unit =
        method = getMethod(classNode, methodName)
        assert(method.desc == desc)
        assert((method.access & Opcodes.ACC_PRIVATE) == Opcodes.ACC_PRIVATE)

    private def checkPublicField(classNode: ClassNode, fliedName: String): Unit =
        method = getField(classNode, fliedName)
        assert((method.access & privateOrProtectedOpcode) == 0)

    private def checkPrivateField(classNode: ClassNode, fliedName: String): Unit =
        method = getField(classNode, fliedName)
        assert((method.access & Opcodes.ACC_PRIVATE) == Opcodes.ACC_PRIVATE)

    private def checkPublicClass(classNode: ClassNode): Unit =
        assert((classNode.access & privateOrProtectedOpcode) == 0)

    override open def initCtx =
        ctx0 = super.initCtx
        ctx0.setSetting(ctx0.settings.experimental, True)

    @Test def publicInBinaryDef(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |class C:\n        |  @publicInBinary private[C] def packagePrivateMethod: Int = 1\n        |  @publicInBinary protected def protectedMethod: Int = 1\n        |  inline def inlined = packagePrivateMethod + protectedMethod\n        |  def testInlined = inlined\n      ".stripMargin

        checkBCode(code): dir =>
            cClass = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            checkPublicMethod(cClass, "packagePrivateMethod", "()I")
            checkPublicMethod(cClass, "protectedMethod", "()I")
            # Check that the @publicInBinary annotated method is called
            testInlined = getMethod(cClass, "testInlined")
            testInlinedInstructions = instructionsFromMethod(testInlined).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                testInlinedInstructions,
                List(Invoke(INVOKEVIRTUAL, "C", "packagePrivateMethod", "()I", False), Invoke(INVOKEVIRTUAL, "C", "protectedMethod", "()I", False))
            )

    @Test def publicInBinaryVal(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |class C:\n        |  @publicInBinary private[C] val packagePrivateVal: Int = 1\n        |  @publicInBinary protected val protectedVal: Int = 1\n        |  @publicInBinary private[C] lazy val lazyPackagePrivateVal: Int = 1\n        |  @publicInBinary protected lazy val lazyProtectedVal: Int = 1\n        |  inline def inlined = packagePrivateVal + protectedVal + lazyPackagePrivateVal + lazyProtectedVal\n        |  def testInlined = inlined\n      ".stripMargin

        checkBCode(code): dir =>
            cClass = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            checkPublicMethod(cClass, "packagePrivateVal", "()I")
            checkPublicMethod(cClass, "protectedVal", "()I")
            checkPublicMethod(cClass, "lazyPackagePrivateVal", "()I")
            checkPublicMethod(cClass, "lazyProtectedVal", "()I")
            # Check that the @publicInBinary annotated method is called
            testInlined = getMethod(cClass, "testInlined")
            testInlinedInstructions = instructionsFromMethod(testInlined).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                testInlinedInstructions,
                List(Invoke(INVOKEVIRTUAL, "C", "packagePrivateVal", "()I", False), Invoke(INVOKEVIRTUAL, "C", "protectedVal", "()I", False), Invoke(INVOKEVIRTUAL, "C", "lazyPackagePrivateVal", "()I", False), Invoke(INVOKEVIRTUAL, "C", "lazyProtectedVal", "()I", False))
            )

    @Test def publicInBinaryVar(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |class C:\n        |  @publicInBinary private[C] var packagePrivateVar: Int = 1\n        |  @publicInBinary protected var protectedVar: Int = 1\n        |  inline def inlined =\n        |    packagePrivateVar = 1\n        |    protectedVar = 1\n        |    packagePrivateVar + protectedVar\n        |  def testInlined = inlined\n      ".stripMargin

        checkBCode(code): dir =>
            cClass = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            checkPublicMethod(cClass, "packagePrivateVar", "()I")
            checkPublicMethod(cClass, "packagePrivateVar_$eq", "(I)V")
            checkPublicMethod(cClass, "protectedVar", "()I")
            checkPublicMethod(cClass, "protectedVar_$eq", "(I)V")
            # Check that the @publicInBinary annotated method is called
            testInlined = getMethod(cClass, "testInlined")
            testInlinedInstructions = instructionsFromMethod(testInlined).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                testInlinedInstructions,
                List(Invoke(INVOKEVIRTUAL, "C", "packagePrivateVar_$eq", "(I)V", False), Invoke(INVOKEVIRTUAL, "C", "protectedVar_$eq", "(I)V", False), Invoke(INVOKEVIRTUAL, "C", "packagePrivateVar", "()I", False), Invoke(INVOKEVIRTUAL, "C", "protectedVar", "()I", False))
            )

    @Test def publicInBinaryGiven(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |class C:\n        |  @publicInBinary private[C] given packagePrivateGiven1: Int = 1\n        |  @publicInBinary protected given protectedGiven1: Int = 1\n        |  @publicInBinary private[C] given packagePrivateGiven2(using Int): Int = 1\n        |  @publicInBinary protected given protectedGiven2(using Int): Int = 1\n        |  inline def inlined =\n        |    packagePrivateGiven1 + protectedGiven1 + packagePrivateGiven2(using 1) + protectedGiven2(using 1)\n        |  def testInlined = inlined\n      ".stripMargin

        checkBCode(code): dir =>
            cClass = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            checkPublicMethod(cClass, "packagePrivateGiven1", "()I")
            checkPublicMethod(cClass, "protectedGiven1", "()I")
            checkPublicMethod(cClass, "packagePrivateGiven2", "(I)I")
            checkPublicMethod(cClass, "protectedGiven2", "(I)I")
            # Check that the @publicInBinary annotated method is called
            testInlined = getMethod(cClass, "testInlined")
            testInlinedInstructions = instructionsFromMethod(testInlined).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                testInlinedInstructions,
                List(Invoke(INVOKEVIRTUAL, "C", "packagePrivateGiven1", "()I", False), Invoke(INVOKEVIRTUAL, "C", "protectedGiven1", "()I", False), Invoke(INVOKEVIRTUAL, "C", "packagePrivateGiven2", "(I)I", False), Invoke(INVOKEVIRTUAL, "C", "protectedGiven2", "(I)I", False))
            )

    @Test def publicInBinaryClassParam(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |class C(\n        |  @publicInBinary private[C] val packagePrivateVal: Int = 1,\n        |  @publicInBinary protected val protectedVal: Int = 1,\n        |) {\n        |  inline def inlined =\n        |    packagePrivateVal + protectedVal\n        |  def testInlined = inlined\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            cClass = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            checkPublicMethod(cClass, "packagePrivateVal", "()I")
            checkPublicMethod(cClass, "protectedVal", "()I")
            # Check that the @publicInBinary annotated method is called
            testInlined = getMethod(cClass, "testInlined")
            testInlinedInstructions = instructionsFromMethod(testInlined).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                testInlinedInstructions,
                List(Invoke(INVOKEVIRTUAL, "C", "packagePrivateVal", "()I", False), Invoke(INVOKEVIRTUAL, "C", "protectedVal", "()I", False))
            )

    @Test def publicInBinaryObject(): Unit =
        code =
            "package foo\n        |import scala.annotation.publicInBinary\n        |private object PrivateObject\n        |@publicInBinary private[foo] object PackagePrivateObject\n        |@publicInBinary protected object ProtectedObject\n      ".stripMargin

        checkBCode(code): dir =>
            privateObject =
                loadClassNode(
                    lookupClass(dir.subdirectoryNamed("foo"), "PrivateObject$.class"),
                    skipDebugInfo = False
                )

            checkPublicClass(privateObject)
            checkPublicField(privateObject, "MODULE$")

            packagePrivateObject =
                loadClassNode(
                    lookupClass(dir.subdirectoryNamed("foo"), "PackagePrivateObject$.class"),
                    skipDebugInfo = False
                )

            checkPublicClass(packagePrivateObject)
            checkPublicField(packagePrivateObject, "MODULE$")

            protectedObject =
                loadClassNode(
                    lookupClass(dir.subdirectoryNamed("foo"), "ProtectedObject$.class"),
                    skipDebugInfo = False
                )

            checkPublicClass(protectedObject)
            checkPublicField(protectedObject, "MODULE$")

    @Test def publicInBinaryTraitDefs(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |trait C:\n        |  @publicInBinary private[C] val packagePrivateVal: Int = 1\n        |  @publicInBinary protected val protectedVal: Int = 1\n        |  @publicInBinary private[C] lazy val packagePrivateLazyVal: Int = 1\n        |  @publicInBinary protected lazy val protectedLazyVal: Int = 1\n        |  @publicInBinary private[C] var packagePrivateVar: Int = 1\n        |  @publicInBinary protected var protectedVar: Int = 1\n        |  @publicInBinary private[C] def packagePrivateDef: Int = 1\n        |  @publicInBinary protected def protectedDef: Int = 1\n        |  inline def inlined =\n        |    packagePrivateVar = 1\n        |    protectedVar = 1\n        |    packagePrivateVal +\n        |    protectedVal +\n        |    packagePrivateLazyVal +\n        |    protectedLazyVal +\n        |    packagePrivateVar +\n        |    protectedVar +\n        |    packagePrivateDef +\n        |    protectedDef\n        |  def testInlined = inlined\n      ".stripMargin

        checkBCode(code): dir =>
            cTrait = loadClassNode(lookupClass(dir, "C.class"), skipDebugInfo = False)
            checkPublicMethod(cTrait, "packagePrivateVal", "()I")
            checkPublicMethod(cTrait, "protectedVal", "()I")
            checkPublicMethod(cTrait, "packagePrivateLazyVal", "()I")
            checkPublicMethod(cTrait, "protectedLazyVal", "()I")
            checkPublicMethod(cTrait, "packagePrivateVar", "()I")
            checkPublicMethod(cTrait, "packagePrivateVar_$eq", "(I)V")
            checkPublicMethod(cTrait, "protectedVar", "()I")
            checkPublicMethod(cTrait, "protectedVar_$eq", "(I)V")
            checkPublicMethod(cTrait, "packagePrivateDef", "()I")
            checkPublicMethod(cTrait, "protectedDef", "()I")
            # Check that the @publicInBinary annotated method is called
            testInlined = getMethod(cTrait, "testInlined")
            testInlinedInstructions = instructionsFromMethod(testInlined).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                testInlinedInstructions,
                List(Invoke(INVOKEINTERFACE, "C", "packagePrivateVar_$eq", "(I)V", True), Invoke(INVOKEINTERFACE, "C", "protectedVar_$eq", "(I)V", True), Invoke(INVOKEINTERFACE, "C", "packagePrivateVal", "()I", True), Invoke(INVOKEINTERFACE, "C", "protectedVal", "()I", True), Invoke(INVOKEINTERFACE, "C", "packagePrivateLazyVal", "()I", True), Invoke(INVOKEINTERFACE, "C", "protectedLazyVal", "()I", True), Invoke(INVOKEINTERFACE, "C", "packagePrivateVar", "()I", True), Invoke(INVOKEINTERFACE, "C", "protectedVar", "()I", True), Invoke(INVOKEINTERFACE, "C", "packagePrivateDef", "()I", True), Invoke(INVOKEINTERFACE, "C", "protectedDef", "()I", True))
            )

    @Test def i13215(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |package foo:\n        |  trait Bar:\n        |    inline def baz = Baz\n        |    def testInlined = baz\n        |  @publicInBinary private[foo] object Baz\n      ".stripMargin

        checkBCode(code): dir =>
            barClass =
                loadClassNode(lookupClass(dir.subdirectoryNamed("foo"), "Bar.class"), skipDebugInfo = False)

            checkPublicMethod(barClass, "testInlined", "()Lfoo/Baz$;")

    @Test def i13215b(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |package foo:\n        |  trait Bar:\n        |    inline def baz = Baz\n        |    def testInlined = baz\n        |  @publicInBinary private object Baz\n      ".stripMargin

        checkBCode(code): dir =>
            barClass =
                loadClassNode(lookupClass(dir.subdirectoryNamed("foo"), "Bar.class"), skipDebugInfo = False)

            checkPublicMethod(barClass, "testInlined", "()Lfoo/Baz$;")

    @Test def i15413(): Unit =
        code =
            "import scala.quoted.*\n        |import scala.annotation.publicInBinary\n        |class Macro:\n        |  inline def foo = Macro.fooImpl\n        |  def test = foo\n        |object Macro:\n        |  @publicInBinary private[Macro] def fooImpl = {}\n      ".stripMargin

        checkBCode(code): dir =>
            macroClass = loadClassNode(lookupClass(dir, "Macro.class"), skipDebugInfo = False)
            testMethod = getMethod(macroClass, "test")
            testInstructions = instructionsFromMethod(testMethod).filter(_.isInstanceOf[Invoke])
            assertSameCode(testInstructions, List(Invoke(INVOKEVIRTUAL, "Macro$", "fooImpl", "()V", False)))

    @Test def i15413b(): Unit =
        code =
            "package foo\n        |import scala.annotation.publicInBinary\n        |class C:\n        |  inline def baz = D.bazImpl\n        |  def test = baz\n        |object D:\n        |  @publicInBinary private[foo] def bazImpl = {}\n      ".stripMargin

        checkBCode(code): dir =>
            barClass =
                loadClassNode(lookupClass(dir.subdirectoryNamed("foo"), "C.class"), skipDebugInfo = False)

            testMethod = getMethod(barClass, "test")
            testInstructions = instructionsFromMethod(testMethod).filter(_.isInstanceOf[Invoke])
            assertSameCode(testInstructions, List(Invoke(INVOKEVIRTUAL, "foo/D$", "bazImpl", "()V", False)))

    @Test def noProtectedAccessorsForBinaryInPublic(): Unit =
        code =
            "import scala.annotation.publicInBinary\n        |package p {\n        |  class A {\n        |    protected def a(): Int = 1\n        |    @publicInBinary protected def b(): Int = 1\n        |  }\n        |}\n        |package q {\n        |  class B extends p.A {\n        |    trait BInner {\n        |      def test1() = a() // protected accessor for `a`\n        |      def test2() = b() // no protected accessor for `b`\n        |    }\n        |  }\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            bClass = loadClassNode(lookupClass(dir.subdirectoryNamed("q"), "B.class"), skipDebugInfo = False)
            assert(bClass.methods.asScala.exists(_.name == "protected$a"))
            assert(bClass.methods.asScala.forall(_.name != "protected$b"))

            bInnerClass =
                loadClassNode(lookupClass(dir.subdirectoryNamed("q"), "B$BInner.class"), skipDebugInfo = False)

            test1Method = getMethod(bInnerClass, "test1")
            test1Instructions = instructionsFromMethod(test1Method).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                test1Instructions,
                List(Invoke(INVOKEINTERFACE, "q/B$BInner", "q$B$BInner$$$outer", "()Lq/B;", True), Invoke(INVOKEVIRTUAL, "q/B", "protected$a", "()I", False))
            )
            test2Method = getMethod(bInnerClass, "test2")
            test2Instructions = instructionsFromMethod(test2Method).filter(_.isInstanceOf[Invoke])
            assertSameCode(
                test2Instructions,
                List(Invoke(INVOKEINTERFACE, "q/B$BInner", "q$B$BInner$$$outer", "()Lq/B;", True), Invoke(INVOKEVIRTUAL, "q/B", "b", "()I", False))
            )
