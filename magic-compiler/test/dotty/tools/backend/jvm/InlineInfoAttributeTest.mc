# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .dotty.tools.backend.jvm.opt import InlineInfoAttribute, InlineInfoAttributePrototype
from .org.junit.Assert import *
from .org.junit import Test
from .org.objectweb.asm import Attribute, ClassReader
from .org.objectweb.asm.tree import ClassNode
from scala.jdk.CollectionConverters import *

class InlineInfoAttributeTest extends DottyBytecodeTest:
    override open def initCtx =
        ctx = super.initCtx
        ctx.setSetting(ctx.settings.opt, True)
        ctx.setSetting(ctx.settings.optInline, List("**", "!java.**"))

    # Each class mentions the other in a generic signature, so whichever is emitted first creates
    # the ClassBType of the other one early. Its InlineInfo must still list the lifted lambda body.
    @Test def liftedMethodsInInlineInfo(): Unit =
        source =
            "class A { def b: Option[B] = None; def f(xs: List[Int]) = xs.map(x => x + 1) }\n        |class B { def a: Option[A] = None; def f(xs: List[Int]) = xs.map(x => x + 1) }\n      ".stripMargin

        checkBCode(source): dir =>
            for cls in List("A", "B"):
                cn = new ClassNode
                new ClassReader(lookupClass(dir, s"{cls}.class")).accept(
                    cn,
                    Array[Attribute](InlineInfoAttributePrototype),
                    ClassReader.SKIP_FRAMES
                )

                inlineInfo =
                    cn.attrs.asScala.collectFirst:
                        case (a: InlineInfoAttribute): a.inlineInfo
                    .get

                lifted = cn.methods.asScala.map(m => (m.name, m.desc)).filter(_._1.contains("$anonfun$")).toSet
                assertTrue(s"no lifted lambda body in {cls}", lifted.nonEmpty)
                assertEquals(cls, lifted, inlineInfo.methodInfos.keySet.intersect(lifted))
