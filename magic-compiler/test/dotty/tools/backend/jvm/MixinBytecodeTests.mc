# package dotty.tools.backend.jvm
from .dotty.tools.io import AbstractFile
from .org.junit.Assert import *
from .org.junit import Test
from scala.jdk.CollectionConverters import *
from .org.objectweb.asm.Opcodes import *
from .org.objectweb.asm.tree import ClassNode
from .dotty.AsmConverters import *
from .dotty import DottyBytecodeTest

class MixinBytecodeTestsNoForwarders extends DottyBytecodeTest:
    override open def initCtx =
        ctx0 = super.initCtx
        ctx0.setSetting(ctx0.settings.XmixinForceForwarders, "false")

    private def getClass(dir: AbstractFile, name: String) =
        loadClassNode(lookupClass(dir, name + ".class"))

    private def checkForwarder(clazz: ClassNode, target: String) =
        f = getMethod(clazz, "f")
        assertSameCode(
            f,
            List(VarOp(ALOAD, 0), Invoke(INVOKESTATIC, target, "f$", s"(L{target};)I", itf = True), Op(IRETURN))
        )

    @Test def t10853(): Unit =
        code =
            "trait F[T1, R] { def apply(funArg: T1): R }\n        |\n        |trait SetOps[A, +C] extends F[A, Boolean] { final def apply(setEl: A): Boolean = false }\n        |\n        |class AbstractSet[A] extends SetOps[A, AbstractSet[A]]\n        |class AbstractSet2[A] extends AbstractSet[A] with SetOps[A, AbstractSet2[A]]\n      ".stripMargin

        checkBCode(code): dir =>
            clsIn = lookupClass(dir, "AbstractSet2.class")
            clsNode = loadClassNode(clsIn)
            assertEquals(clsNode.methods.asScala.map(_.name).toList, List("<init>"))  # no bridge for apply (there's already one in AbstractSet)

    @Test def traitMethodForwarders(): Unit =
        code =
            "trait T1 { def f = 1 }\n        |trait T2 extends T1 { override def f = 2 }\n        |trait T3 { self: T1 => override def f = 3 }\n        |\n        |abstract class A1 { def f: Int }\n        |class A2 { def f: Int = 4 }\n        |\n        |trait T4 extends A1 { def f = 5 }\n        |trait T5 extends A2 { override def f = 6 }\n        |\n        |trait T6 { def f: Int }\n        |trait T7 extends T6 { abstract override def f = super.f + 1 }\n        |\n        |trait T8 { override def clone() = super.clone() }\n        |\n        |class A3 extends T1 { override def f = 7 }\n        |\n        |class C1 extends T1\n        |class C2 extends T2\n        |class C3 extends T1 with T2\n        |class C4 extends T2 with T1\n        |class C5 extends T1 with T3\n        |\n        |// traits extending a class that defines f\n        |class C6 extends T4\n        |class C7 extends T5\n        |class C8 extends A1 with T4\n        |class C9 extends A2 with T5\n        |\n        |// T6: abstract f in trait\n        |class C10 extends T6 with T1\n        |class C11 extends T6 with T2\n        |abstract class C12 extends A1 with T6\n        |class C13 extends A2 with T6\n        |class C14 extends T4 with T6\n        |class C15 extends T5 with T6\n        |\n        |// superclass overrides a trait method\n        |class C16 extends A3\n        |class C17 extends A3 with T1\n        |\n        |// abstract override\n        |class C18 extends T6 { def f = 22 }\n        |class C19 extends C18 with T7\n        |\n        |class C20 extends T8\n      ".stripMargin

        checkBCode(code): dir =>
            noForwarder = List("C1", "C2", "C3", "C4", "C10", "C11", "C12", "C13", "C16", "C17")
            noForwarderClasses = noForwarder.map(cn => loadClassNode(lookupClass(dir, cn + ".class")))
            for cn in noForwarderClasses:
                meth = cn.methods.asScala.find(_.name == "f")
                assert(meth.isEmpty, s"failed for {cn.name}")
            checkForwarder(getClass(dir, "C5"), "T3")
            checkForwarder(getClass(dir, "C6"), "T4")
            checkForwarder(getClass(dir, "C7"), "T5")
            checkForwarder(getClass(dir, "C8"), "T4")
            checkForwarder(getClass(dir, "C9"), "T5")
            checkForwarder(getClass(dir, "C14"), "T4")
            checkForwarder(getClass(dir, "C15"), "T5")
            assertSameCode(getMethod(getClass(dir, "C18"), "f"), List(IntOp(BIPUSH, 22), Op(IRETURN)))
            checkForwarder(getClass(dir, "C19"), "T7")
            assertSameCode(
                getMethod(getClass(dir, "C19"), "T7$$super$f"),
                List(VarOp(ALOAD, 0), Invoke(INVOKESPECIAL, "C18", "f", "()I", itf = False), Op(IRETURN))
            )
            assertInvoke(getMethod(getClass(dir, "C20"), "clone"), "T8", "clone$")  # mixin forwarder

    @Test def noTraitMethodForwardersForOverloads(): Unit =
        code =
            "trait T1 { def f(x: Int) = 0 }\n        |trait T2 { def f(x: String) = 1 }\n        |class C extends T1 with T2\n      ".stripMargin

        checkBCode(code)(dir => assert(not getClass(dir, "C").methods.asScala.exists(_.name == "f")))

    @Test def traitMethodForwardersForJavaDefaultMethods(): Unit =
        j1 = "interface J1 { int f(); }"
        j2 = "interface J2 { default int f() { return 1; } }"
        j3 = "interface J3 extends J1 { default int f() { return 2; } }"
        j4 = "interface J4 extends J2 { default int f() { return 3; } }"

        code =
            "trait T1 extends J2 { override def f = 4 }\n        |trait T2 { self: J2 => override def f = 5 }\n        |\n        |class K1 extends J2\n        |class K2 extends J1 with J2\n        |class K3 extends J2 with J1\n        |\n        |class K4 extends J3\n        |class K5 extends J3 with J1\n        |class K6 extends J1 with J3\n        |\n        |class K7 extends J4\n        |class K8 extends J4 with J2\n        |class K9 extends J2 with J4\n        |\n        |class K10 extends T1 with J2\n        |class K11 extends J2 with T1\n        |\n        |class K12 extends J2 with T2\n      ".stripMargin

        checkBCode(scalaSources = List(code), javaSources = List(j1, j2, j3, j4)): dir =>
            noForwarder = List("K1", "K2", "K3", "K4", "K5", "K6", "K7", "K8", "K9", "K10", "K11")
            for cn in noForwarder: assert(not getClass(dir, cn).methods.asScala.exists(_.name == "f"))
            checkForwarder(getClass(dir, "K12"), "T2")

    @Test def mixinForwarders(): Unit =
        code = "trait T { def f = 1 }\n        |class C extends T\n      ".stripMargin
        checkBCode(code)(dir => assert(not getClass(dir, "C").methods.asScala.exists(_.name == "f")))

    @Test def sd143a(): Unit =
        code =
            "trait A { def m = 1 }\n        |class B extends A { override def m = 2 }\n        |trait T extends A\n        |class C extends B with T {\n        |  override def m = super[T].m\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            cls = getClass(dir, "C")
            instrs = getInstructions(cls, "m")
            assert(
                instrs.contains(Invoke(INVOKESTATIC, "A", "m$", "(LA;)I", itf = True)),
                instrs.mkString("\n")
            )

    @Test def sd143b(): Unit =
        jCode = "interface A { default int m() { return 1; } }"

        code =
            "class B extends A { override def m = 2 }\n        |trait T extends A\n        |class C extends B with T {\n        |  override def m = super[T].m\n        |}\n      ".stripMargin

        checkBCode(scalaSources = List(code), javaSources = List(jCode)): dir =>
            cls = getClass(dir, "C")
            instrs = getInstructions(cls, "m")
            # REVIEW: scala2 called T.m here, we call A.m, but it should be the same? invokespecial only requires direct parents for interfaces
            assert(instrs.contains(Invoke(INVOKESPECIAL, "A", "m", "()I", itf = True)), instrs.mkString("\n"))

    @Test def sd143c(): Unit =
        # Allow super calls to class methods of indirect super classes
        code =
            "class A { def f = 1 }\n        |class B extends A\n        |trait T extends A { override def f = 2 }\n        |class C extends B with T {\n        |  def t1 = super[B].f\n        |  def t2 = super.f\n        |  def t3 = super[T].f\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            t1 = getInstructions(c, "t1")
            # REVIEW: scala2 called A.f here, we call B.f, but this seems simpler since A is not a direct parent of C
            assert(t1.contains(Invoke(INVOKESPECIAL, "B", "f", "()I", itf = False)), t1.mkString("\n"))
            t2 = getInstructions(c, "t2")
            invStat = Invoke(INVOKESTATIC, "T", "f$", "(LT;)I", itf = True)
            assert(t2.contains(invStat), t2.mkString("\n"))
            t3 = getInstructions(c, "t3")
            assert(t3.contains(invStat), t3.mkString("\n"))

    @Test def sd143d(): Unit =
        jCode = "interface T { default int f() { return 1; } }"

        code =
            "trait U1 extends T\n        |trait U2 extends T\n        |class C extends U1 with U2 { def t = super.f }\n      ".stripMargin

        checkBCode(scalaSources = List(code), javaSources = List(jCode)): dir =>
            c = getClass(dir, "C")
            t = getInstructions(c, "t")
            # REVIEW: the following comment is from scala2 where U1.f was selected, presumably T.f is better?
            # super call to T.f in C is allowed even if T is not a direct parent, the compiler
            # picks U1 as receiver in the invokespecial descriptor.
            assert(t.contains(Invoke(INVOKESPECIAL, "T", "f", "()I", itf = True)), t.mkString("\n"))

    @Test def sd210(): Unit =
        jCode = "interface A { default int m() { return 1; } }"

        # used to crash in the backend (scala/scala-dev#210) under `-Xmixin-force-forwarders:true`
        code1 =
            "trait B1 extends A // called \"B1\" not \"B\" due to scala-dev#214\n        |class C extends B1\n      ".stripMargin

        checkBCode(scalaSources = List(code1), javaSources = List(jCode)): dir =>  # ok, no forwarder
            assert(not getClass(dir, "C").methods.asScala.exists(_.name == "m"))
        code3 = "abstract class B { def m: Int }\n        |class C extends B with A\n      ".stripMargin
        checkBCode(scalaSources = List(code3), javaSources = List(jCode)): dir =>
            # invokespecial to A.m is correct here: A is an interface, so resolution starts at A.
            # https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-6.html#jvms-6.5.invokespecial
            ins3 = getInstructions(getClass(dir, "C"), "m")
            assert(ins3.contains(Invoke(INVOKESPECIAL, "A", "m", "()I", itf = True)), ins3.mkString("\n"))

        code4 =
            "trait B { self: A => override def m = 2 }\n        |class C extends A with B // forwarder, invokestatic B.m$\n      ".stripMargin

        checkBCode(scalaSources = List(code4), javaSources = List(jCode)): dir =>
            ins4 = getInstructions(getClass(dir, "C"), "m")
            assert(ins4.contains(Invoke(INVOKESTATIC, "B", "m$", "(LB;)I", itf = True)), ins4.mkString("\n"))

        # scala-only example
        code5 =
            "trait AS { def m = 1 }\n        |abstract class B { def m: Int }\n        |class C extends B with AS // forwarder, invokestatic AS.m$\n      ".stripMargin

        checkBCode(code5): dir =>
            ins5 = getInstructions(getClass(dir, "C"), "m")
            assert(ins5.contains(Invoke(INVOKESTATIC, "AS", "m$", "(LAS;)I", itf = True)), ins5.mkString("\n"))

class MixinBytecodeTestsWithForwarders extends DottyBytecodeTest:
    private def getClass(dir: AbstractFile, name: String) =
        loadClassNode(lookupClass(dir, name + ".class"))

    @Test def sd224(): Unit =
        jCode = "interface T { default int f() { return 1; } }"
        code = "trait U extends T\n        |class C extends U { def t = super.f }\n      ".stripMargin
        checkBCode(scalaSources = List(code), javaSources = List(jCode)): dir =>
            ins = getInstructions(getClass(dir, "C"), "t")
            # REVIEW: scala2 called U.f here, but this should be fine? T is an interface so no need to be a direct parent for invokespecial
            assert(ins.contains(Invoke(INVOKESPECIAL, "T", "f", "()I", itf = True)), ins.mkString("\n"))

    @Test def noMinimizeJavaInterfaces(): Unit =
        jCode = "interface T { default int f() { return 1; } }"

        code =
            "trait U extends T { override def f() = 2 }\n        |class C extends T with U { def t = super[T].f }\n      ".stripMargin

        checkBCode(scalaSources = List(code), javaSources = List(jCode)): dir =>
            c = getClass(dir, "C")
            assert(c.interfaces.asScala.toList.sorted == List("T", "U"), c.interfaces.asScala.mkString(", "))
            ins = getInstructions(c, "t")
            assert(ins.contains(Invoke(INVOKESPECIAL, "T", "f", "()I", itf = True)), ins.mkString("\n"))

    @Test def noMinimizeScalaTraitAccessingJavaMember(): Unit =
        jCode = "interface A { default int f() { return 1; } }"

        code =
            "trait U extends A\n        |trait V extends U\n        |class C extends U with V { def t = super.f() }\n      ".stripMargin

        checkBCode(scalaSources = List(code), javaSources = List(jCode)): dir =>
            c = getClass(dir, "C")
            ins = getInstructions(c, "t")
            # REVIEW: in scala2 both instances of "A" were "U" instead. But we don't need U at all, so this should be ok?
            assert(c.interfaces.asScala.toList.sorted == List("A", "V"), c.interfaces.asScala.mkString(", "))
            assert(ins.contains(Invoke(INVOKESPECIAL, "A", "f", "()I", itf = True)), ins.mkString("\n"))

    def invSt(instrs: List[Instruction], receiver: String, method: String = "f$", itf: Boolean = True): Unit =
        assert(
            instrs.contains(Invoke(INVOKESTATIC, receiver, method, s"(L{receiver};)I", itf)),
            instrs.mkString("\n")
        )

    def invSp(instrs: List[Instruction], receiver: String, method: String = "f", sig: String = "()I", itf: Boolean = True): Unit =
        assert(instrs.contains(Invoke(INVOKESPECIAL, receiver, method, sig, itf)), instrs.mkString("\n"))

    @Test def superCalls1(): Unit =
        code =
            "trait T { def f = 1 }\n        |trait U extends T\n        |class C extends U { def t = super.f }\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            assert(c.interfaces.asScala.toList == List("U"), c.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c, "t"), "T")
            invSt(getInstructions(c, "f"), "T")

    @Test def superCalls2(): Unit =
        code =
            "class A { def f = 1 }\n        |trait T extends A { override def f = 2 }\n        |class B extends A\n        |class C extends B with T {\n        |  def t1 = super.f\n        |  def t2 = super[T].f\n        |  def t3 = super[B].f\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            invSt(getInstructions(c, "f"), "T")
            invSt(getInstructions(c, "t1"), "T")
            invSt(getInstructions(c, "t2"), "T")
            # REVIEW: scala2 called A here
            invSp(getInstructions(c, "t3"), "B", itf = False)

    @Test def superCalls3(): Unit =
        code =
            "class A { def f = 1 }\n        |trait T extends A\n        |class B extends A { override def f = 2 }\n        |class C extends B with T {\n        |  def t1 = super.f\n        |  // def t2 = super[T].f // error: cannot emit super call. tested in sd143\n        |  def t3 = super[B].f\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            invSp(getInstructions(c, "t1"), "B", itf = False)
            invSp(getInstructions(c, "t3"), "B", itf = False)
            assert(not c.methods.asScala.exists(_.name == "f"))

    @Test def superCalls4(): Unit =
        code =
            "trait T1 { def f = 1 }\n        |trait T2 { self: T1 => override def f = 2 }\n        |trait U extends T1 with T2\n        |class C extends U {\n        |  def t1 = super.f\n        |  def t2 = super[U].f\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            assert(c.interfaces.asScala.toList == List("U"), c.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c, "f"), "T2")
            invSt(getInstructions(c, "t1"), "T2")
            invSt(getInstructions(c, "t2"), "T2")

    @Test def superCalls5(): Unit =
        code =
            "trait T1 { def f = 1 }\n        |trait T2 { self: T1 => override def f = 2 }\n        |trait U extends T1 with T2\n        |class C extends U with T1 with T2\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            # T1, T2 removed by minimizeParents
            assert(c.interfaces.asScala.toList == List("U"), c.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c, "f"), "T2")

    @Test def superCalls6(): Unit =
        code =
            "trait T { override def hashCode = -1 }\n        |trait U extends T\n        |class C extends U {\n        |  def t1 = super[U].hashCode\n        |  def t2 = super.hashCode\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            assert(c.interfaces.asScala.toList == List("U"), c.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c, "hashCode"), "T", "hashCode$")
            invSt(getInstructions(c, "t1"), "T", "hashCode$")
            invSt(getInstructions(c, "t2"), "T", "hashCode$")

    @Test def superCalls7(): Unit =
        code =
            "trait T { def f = 1 }\n        |trait U1 extends T { override def f = 2 }\n        |trait U2 extends T { override def f = 3 }\n        |class C1 extends T with U1 with U2 {\n        |  def t1 = super.f\n        |  def t2 = super[T].f\n        |  def t3 = super[U1].f\n        |  def t4 = super[U2].f\n        |}\n        |class C2 extends T with U2 with U1 {\n        |  def t1 = super.f\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c1 = getClass(dir, "C1")
            c2 = getClass(dir, "C2")
            assert(
                c1.interfaces.asScala.sorted.toList == List("U1", "U2"),
                c1.interfaces.asScala.mkString(", ")
            )
            assert(
                c2.interfaces.asScala.sorted.toList == List("U1", "U2"),
                c2.interfaces.asScala.mkString(", ")
            )
            invSt(getInstructions(c1, "f"), "U2")
            invSt(getInstructions(c1, "t1"), "U2")
            invSt(getInstructions(c1, "t2"), "T")
            invSt(getInstructions(c1, "t3"), "U1")
            invSt(getInstructions(c1, "t4"), "U2")
            invSt(getInstructions(c2, "f"), "U1")
            invSt(getInstructions(c2, "t1"), "U1")

    @Test def superCalls8(): Unit =
        code =
            "trait T1 { def f = 1 }\n        |trait T2 { self: T1 => override def f = 2 }\n        |trait U extends T1 with T2\n        |trait V extends U with T2\n        |class C extends V {\n        |  def t1 = super.f\n        |  def t2 = super[V].f\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            assert(c.interfaces.asScala.toList == List("V"), c.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c, "f"), "T2")
            invSt(getInstructions(c, "t1"), "T2")
            invSt(getInstructions(c, "t2"), "T2")

    @Test def superCalls9(): Unit =
        code =
            "trait T { def f: Int }\n        |trait U1 extends T { def f = 0 }\n        |trait U2 extends T { override def f = 1 }\n        |trait V extends U1\n        |\n        |trait W1 extends V with U2\n        |class C1 extends W1 with U2\n        |\n        |trait W2 extends V with U2 { override def f = super[U2].f }\n        |class C2 extends W2 with U2\n        |\n        |trait W3 extends V with U2 { override def f = super.f }\n        |class C3 extends W3 with U2\n      ".stripMargin

        checkBCode(code): dir =>
            c1 = getClass(dir, "C1")
            c2 = getClass(dir, "C2")
            c3 = getClass(dir, "C3")
            assert(c1.interfaces.asScala.toList == List("W1"), c1.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c1, "f"), "U2")
            assert(c2.interfaces.asScala.toList == List("W2"), c1.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c2, "f"), "W2")
            assert(c3.interfaces.asScala.toList == List("W3"), c3.interfaces.asScala.mkString(", "))
            invSt(getInstructions(c3, "W3$$super$f"), "U2")
            invSt(getInstructions(c3, "f"), "W3")

    @Test def superReceiver(): Unit =
        code =
            "trait A {\n        |  def m = 1\n        |}\n        |trait B extends A\n        |class SK\n        |class C extends SK with B {\n        |  override def m = super.m + 1\n        |}\n      ".stripMargin

        checkBCode(code): dir =>
            c = getClass(dir, "C")
            assertInvoke(getInstructions(c, "m"), "A", "m$")
