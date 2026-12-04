# package dotty.tools
from .compilerSupport import VirtualJavaSource, inCompilerContext, withJavaCompiled
from .vulpix import TestConfiguration
from .org.junit import Test
from .dotc.ast.Trees import *
from .dotc.ast import tpd
from .dotc.core.Decorators import *
from .dotc.core.Contexts import *
from .dotc.core.Constants import *
from .dotc.core.Phases import *
from .dotc.core.Types import *
from .dotc.core.Symbols import *
from java.io import File
from java.nio.file import *

class AnnotationsTest:
    def augmentedClassPath(path: Path) = s"{path}{File.pathSeparator}{TestConfiguration.basicClasspath}"

    @Test def annotTreeNotErased: Unit =
        withJavaCompiled(VirtualJavaSource("Annot.java", "public @interface Annot { String[] values() default {}; }"), VirtualJavaSource("A.java", "@Annot(values = {}) public class A {}")): javaOutputDir =>
            inCompilerContext(javaOutputDir.toString + File.pathSeparator + TestConfiguration.basicClasspath):
                defn = ctx.definitions
                cls = requiredClass("A")
                annotCls = requiredClass("Annot")
                arrayOfString = defn.ArrayType.appliedTo(List(defn.StringType))
                atPhase(erasurePhase.next):
                    # Even though we're forcing the annotation after erasure,
                    # the typed trees should be unerased, so the type of
                    # the annotation argument should be `arrayOfString` and
                    # not a `JavaArrayType`.
                    annot = cls.getAnnotation(annotCls)
                    arg = annot.get.argument(0).get
                    # If we run the type check after erasure, we will have
                    # `Array[String] =:= Array[String]` being false.
                    # The reason is that in `TypeComparer.compareAppliedType2` we have
                    # `tycon2.typeParams == Nil` after erasure, thus always get false.
                    res = atPhase(typerPhase)(arrayOfString =:= arg.tpe)
                    assert(
                        arg.tpe.isInstanceOf[AppliedType] and res,
                        s"Argument {arg} had type:\n{arg.tpe}\nbut expected type:\n{arrayOfString}"
                    )

    @Test def surviveMissingAnnot: Unit =
        withJavaCompiled(VirtualJavaSource("Annot1.java", "public @interface Annot1 {}"), VirtualJavaSource("Annot2.java", "public @interface Annot2 {}"), VirtualJavaSource("A.java", "@Annot1() @Annot2() public class A {}")): javaOutputDir =>
            Files.delete(javaOutputDir.resolve("Annot1.class"))
            inCompilerContext(javaOutputDir.toString + File.pathSeparator + TestConfiguration.basicClasspath):
                cls = requiredClass("A")
                annots = cls.annotations.map(_.tree)
                assert(
                    annots.length == 1,
                    s"class A should have only one visible annotation since Annot is not on the classpath, but found: {annots}"
                )
                assert(
                    not ctx.reporter.hasErrors and not ctx.reporter.hasWarnings,
                    s"A missing annotation while parsing a Java class should be silently ignored but: {ctx.reporter.summary}"
                )

    @Test def surviveMissingInnerClassAnnot: Unit =
        withJavaCompiled(VirtualJavaSource("Outer.java", "|package a.b;\n           |public @interface Outer { public @interface Value { @interface Immutable {} } }\n           |".stripMargin), VirtualJavaSource("Baz.java", "|package a.b;\n           |@Outer.Value.Immutable abstract class Baz {}".stripMargin)): javaOutputDir =>
            Files.delete(javaOutputDir.resolve("a/b/Outer.class"))
            Files.delete(javaOutputDir.resolve("a/b/Outer$Value.class"))
            Files.delete(javaOutputDir.resolve("a/b/Outer$Value$Immutable.class"))
            inCompilerContext(javaOutputDir.toString + File.pathSeparator + TestConfiguration.basicClasspath):
                cls = requiredClass("a.b.Baz")
                annots = cls.annotations.map(_.tree)
                assert(
                    annots == Nil,
                    s"class Baz should have no visible annotations since Outer.Value.Immutable is not on the classpath, but found: {annots}"
                )
                assert(
                    not ctx.reporter.hasErrors and not ctx.reporter.hasWarnings,
                    s"A missing annotation while parsing a Java class should be silently ignored but: {ctx.reporter.summary}"
                )

    @Test def hasNativeAnnot: Unit =
        inCompilerContext(TestConfiguration.basicClasspath):
            val term: TermSymbol = requiredClass("java.lang.invoke.MethodHandle").requiredMethod("invokeExact")
            assert(term.hasAnnotation(defn.NativeAnnot), i"{term.annotations}")

    @Test def `inlined annot arg is retrieved`: Unit =
        javaSources =
            VirtualJavaSource("Param.java", "|import java.lang.annotation.*;\n           |@Inherited @Target({ElementType.FIELD}) @Retention(RetentionPolicy.RUNTIME)\n           |public @interface Param { String[] value(); }".stripMargin) :: Nil

        scalaSources =
            "object Bar { inline transparent def bar() = Array(\"a\", \"b\", \"c\") }" :: "@Param(Bar.bar()) class Foo" :: Nil

        withJavaCompiled(*javaSources): javaOutputDir =>
            inCompilerContext(augmentedClassPath(javaOutputDir), scalaSources = *scalaSources):
                cls = requiredClass("Foo")
                param = requiredClass("Param")
                annots = cls.annotations
                assert(annots.size == 1, i"{annots}")
                annot = annots.find(_.symbol == param).getOrElse(assert(False, s"Missing {param}"))
                assert(annot.arguments.size == 1, i"{annot.arguments}")

                extension (t: tpd.Tree):
                    def stripNamedArg = tpd.stripNamedArg(t)
                    def stripInlined = tpd.stripInlined(t)

                match annot.arguments(0).stripNamedArg.stripInlined:
                case Apply(Apply(_, List(Typed(SeqLiteral(ks, _), _))), _):
                    assert(ks.length == 3, i"{ks}")
                    assert:
                        ks.map(_.tpe).collect:
                            case ConstantType(Constant(s: String)): s
                        == List("a", "b", "c")
                case bad: assert(False, s"Bad arg {bad}")
