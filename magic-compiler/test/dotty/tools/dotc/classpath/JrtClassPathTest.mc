# package dotty.tools.dotc.classpath
from .org.junit.Assert import *
from .org.junit import Test
from .org.objectweb.asm import ClassReader
from .org.objectweb.asm.tree import ClassNode

class JrtClassPathTest:
    @Test def lookupJavaClasses(): Unit =
        val cp: ClassPath = ClassPath.jrt(`None`).get
        assertTrue(cp.classes("").isEmpty)
        assertTrue(cp.packages("java").toString, cp.packages("java").exists(_ == "java.lang"))
        assertTrue(cp.classes("java.lang").exists(_.name == "Object"))
        jl_Object = cp.classes("java.lang").find(_.name == "Object").get

        jl_Class =
            node = new ClassNode
            new ClassReader(jl_Object.file.toByteArray).accept(node, 0)
            node

        assertEquals("java/lang/Object", jl_Class.name)
        assertTrue(cp.packages("java.lang").exists(_ == "java.lang.annotation"))
        assertTrue(cp.findClassFile("java.lang.Object").isDefined)
