# package dotty.tools
# package dotc
# package parsing
from .dotty.tools.dotc.ast.Trees import *
from .org.junit.Assert import *
from .org.junit import Test

class DocstringTests extends DocstringTest:
    @Test def noComment =
        from .dotty.tools.dotc.ast.untpd import *
        source = "class Class"
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)):
                assert(
                    c.rawComment.map(_.raw) == `None`,
                    "Should not have a comment, mainly used for exhaustive tests"
                )

    @Test def singleClassInPackage =
        source =
            "\n      |package a\n      |\n      |/** Hello world! */\n      |class Class(val x: String)\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(name, _) as t)) if name.toString == "Class":
                checkDocString(t.rawComment.map(_.raw), "/** Hello world! */")

    @Test def multipleOpenedOnSingleClassInPackage =
        source =
            "\n      |package a\n      |\n      |/** Hello /* multiple open */ world! */\n      |class Class(val x: String)\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(name, _) as t)) if name.toString == "Class":
                checkDocString(t.rawComment.map(_.raw), "/** Hello /* multiple open */ world! */")

    @Test def multipleClassesInPackage: Unit =
        source =
            "\n      |package a\n      |\n      |/** Class1 docstring */\n      |class Class1(val x: String)\n      |\n      |/** Class2 docstring */\n      |class Class2(val x: String)\n      ".stripMargin

        checkCompile("typer", source): (_, ctx) =>
            match ctx.compilationUnit.untpdTree:
            case PackageDef(_, Seq(TypeDef(_, _) as c1, TypeDef(_, _) as c2)):
                checkDocString(c1.rawComment.map(_.raw), "/** Class1 docstring */")
                checkDocString(c2.rawComment.map(_.raw), "/** Class2 docstring */")

    @Test def singleCaseClassWithoutPackage =
        source =
            "\n      |/** Class without package */\n      |case class Class(val x: Int)\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(_, _) as t)):
                checkDocString(t.rawComment.map(_.raw), "/** Class without package */")

    @Test def SingleTraitWihoutPackage =
        source = "/** Trait docstring */\ntrait Trait"
        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(_, _) as t)):
                checkDocString(t.rawComment.map(_.raw), "/** Trait docstring */")

    @Test def multipleTraitsWithoutPackage =
        source =
            "\n      |/** Trait1 docstring */\n      |trait Trait1\n      |\n      |/** Trait2 docstring */\n      |trait Trait2\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(_, _) as t1, TypeDef(_, _) as t2)):
                checkDocString(t1.rawComment.map(_.raw), "/** Trait1 docstring */")
                checkDocString(t2.rawComment.map(_.raw), "/** Trait2 docstring */")

    @Test def multipleMixedEntitiesWithPackage =
        source =
            "\n      |/** Trait1 docstring */\n      |trait Trait1\n      |\n      |/** Class2 docstring */\n      |class Class2(val x: Int)\n      |\n      |/** CaseClass3 docstring */\n      |case class CaseClass3()\n      |\n      |case class NoComment()\n      |\n      |/** AbstractClass4 docstring */\n      |abstract class AbstractClass4(val x: Int)\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(_, _) as t1, TypeDef(_, _) as c2, TypeDef(_, _) as cc3, _, TypeDef(_, _) as ac4)):
                checkDocString(t1.rawComment.map(_.raw), "/** Trait1 docstring */")
                checkDocString(c2.rawComment.map(_.raw), "/** Class2 docstring */")
                checkDocString(cc3.rawComment.map(_.raw), "/** CaseClass3 docstring */")
                checkDocString(ac4.rawComment.map(_.raw), "/** AbstractClass4 docstring */")

    @Test def nestedClass =
        source =
            "\n      |/** Outer docstring */\n      |class Outer {\n      |  /** Inner docstring */\n      |  class Inner(val x: Int)\n      |}\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(_, Template(_, _, _, _) as tpl) as outer)):
                checkDocString(outer.rawComment.map(_.raw), "/** Outer docstring */")
                match tpl.body:
                case (TypeDef(_, _) as inner) :: _:
                    checkDocString(inner.rawComment.map(_.raw), "/** Inner docstring */")
                case _: assert(False, "Couldn't find inner class")

    @Test def nestedClassThenOuter =
        source =
            "\n      |/** Outer1 docstring */\n      |class Outer1 {\n      |  /** Inner docstring */\n      |  class Inner(val x: Int)\n      |}\n      |\n      |/** Outer2 docstring */\n      |class Outer2\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(TypeDef(_, Template(_, _, _, _) as tpl) as o1, TypeDef(_, _) as o2)):
                checkDocString(o1.rawComment.map(_.raw), "/** Outer1 docstring */")
                checkDocString(o2.rawComment.map(_.raw), "/** Outer2 docstring */")
                match tpl.body:
                case (TypeDef(_, _) as inner) :: _:
                    checkDocString(inner.rawComment.map(_.raw), "/** Inner docstring */")
                case _: assert(False, "Couldn't find inner class")

    @Test def objects =
        source =
            "\n      |package p\n      |\n      |/** Object1 docstring */\n      |object Object1\n      |\n      |/** Object2 docstring */\n      |object Object2\n      ".stripMargin

        checkFrontend(source):
            case PackageDef(_, Seq(o1: MemberDef[Untyped], o2: MemberDef[Untyped])) as p:
                assertEquals(o1.name.toString, "Object1")
                checkDocString(o1.rawComment.map(_.raw), "/** Object1 docstring */")
                assertEquals(o2.name.toString, "Object2")
                checkDocString(o2.rawComment.map(_.raw), "/** Object2 docstring */")

    @Test def objectsNestedClass =
        source =
            "\n      |package p\n      |\n      |/** Object1 docstring */\n      |object Object1\n      |\n      |/** Object2 docstring */\n      |object Object2 {\n      |  class A1\n      |  /** Inner docstring */\n      |  class Inner\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(o1: ModuleDef, o2: ModuleDef)) as p:
                assert(o1.name.toString == "Object1")
                checkDocString(o1.rawComment.map(_.raw), "/** Object1 docstring */")
                assert(o2.name.toString == "Object2")
                checkDocString(o2.rawComment.map(_.raw), "/** Object2 docstring */")
                match o2.impl.body:
                case _ :: (TypeDef(_, _) as inner) :: _:
                    checkDocString(inner.rawComment.map(_.raw), "/** Inner docstring */")
                case _: assert(False, "Couldn't find inner class")

    @Test def packageObject =
        source =
            "\n      |/** Package object docstring */\n      |package object foo {\n      |  /** Boo docstring */\n      |  case class Boo()\n      |\n      |  /** Trait docstring */\n      |  trait Trait\n      |\n      |  /** InnerObject docstring */\n      |  object InnerObject {\n      |    /** InnerClass docstring */\n      |    class InnerClass\n      |  }\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(p: ModuleDef)):
                checkDocString(p.rawComment.map(_.raw), "/** Package object docstring */")
                match p.impl.body:
                case (b: TypeDef) :: (t: TypeDef) :: (o: ModuleDef) :: Nil:
                    checkDocString(b.rawComment.map(_.raw), "/** Boo docstring */")
                    checkDocString(t.rawComment.map(_.raw), "/** Trait docstring */")
                    checkDocString(o.rawComment.map(_.raw), "/** InnerObject docstring */")
                    checkDocString(
                        o.impl.body.head.asInstanceOf[TypeDef].rawComment.map(_.raw),
                        "/** InnerClass docstring */"
                    )
                case _: assert(False, "Incorrect structure inside package object")

    @Test def multipleDocStringsBeforeEntity =
        source =
            "\n      |/** First comment */\n      |/** Second comment */\n      |/** Real comment */\n      |class Class\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)): checkDocString(c.rawComment.map(_.raw), "/** Real comment */")

    @Test def multipleDocStringsBeforeAndAfter =
        source =
            "\n      |/** First comment */\n      |/** Second comment */\n      |/** Real comment */\n      |class Class\n      |/** Following comment 1 */\n      |/** Following comment 2 */\n      |/** Following comment 3 */\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)): checkDocString(c.rawComment.map(_.raw), "/** Real comment */")

    @Test def valuesWithDocString =
        source =
            "\n      |object Object {\n      |  /** val1 */\n      |  val val1 = 1\n      |\n      |  /** val2 */\n      |  val val2: Int = 2\n      |  /** bogus docstring */\n      |\n      |  /** bogus docstring */\n      |  /** val3 */\n      |  val val3: List[Int] = 1 :: 2 :: 3 :: Nil\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(o: ModuleDef)):
                match o.impl.body:
                case (v1: MemberDef) :: (v2: MemberDef) :: (v3: MemberDef) :: Nil:
                    checkDocString(v1.rawComment.map(_.raw), "/** val1 */")
                    checkDocString(v2.rawComment.map(_.raw), "/** val2 */")
                    checkDocString(v3.rawComment.map(_.raw), "/** val3 */")
                case _: assert(False, "Incorrect structure inside object")

    @Test def varsWithDocString =
        source =
            "\n      |object Object {\n      |  /** var1 */\n      |  var var1 = 1\n      |\n      |  /** var2 */\n      |  var var2: Int = 2\n      |  /** bogus docstring */\n      |\n      |  /** bogus docstring */\n      |  /** var3 */\n      |  var var3: List[Int] = 1 :: 2 :: 3 :: Nil\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(o: ModuleDef)):
                match o.impl.body:
                case (v1: MemberDef) :: (v2: MemberDef) :: (v3: MemberDef) :: Nil:
                    checkDocString(v1.rawComment.map(_.raw), "/** var1 */")
                    checkDocString(v2.rawComment.map(_.raw), "/** var2 */")
                    checkDocString(v3.rawComment.map(_.raw), "/** var3 */")
                case _: assert(False, "Incorrect structure inside object")

    @Test def defsWithDocString =
        source =
            "\n      |object Object {\n      |  /** def1 */\n      |  def def1 = 1\n      |\n      |  /** def2 */\n      |  def def2: Int = 2\n      |  /** bogus docstring */\n      |\n      |  /** bogus docstring */\n      |  /** def3 */\n      |  def def3: List[Int] = 1 :: 2 :: 3 :: Nil\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(o: ModuleDef)):
                match o.impl.body:
                case (v1: MemberDef) :: (v2: MemberDef) :: (v3: MemberDef) :: Nil:
                    checkDocString(v1.rawComment.map(_.raw), "/** def1 */")
                    checkDocString(v2.rawComment.map(_.raw), "/** def2 */")
                    checkDocString(v3.rawComment.map(_.raw), "/** def3 */")
                case _: assert(False, "Incorrect structure inside object")

    @Test def typesWithDocString =
        source =
            "\n      |object Object {\n      |  /** type1 */\n      |  type T1 = Int\n      |\n      |  /** type2 */\n      |  type T2 = String\n      |  /** bogus docstring */\n      |\n      |  /** bogus docstring */\n      |  /** type3 */\n      |  type T3 = T2\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(o: ModuleDef)):
                match o.impl.body:
                case (v1: MemberDef) :: (v2: MemberDef) :: (v3: MemberDef) :: Nil:
                    checkDocString(v1.rawComment.map(_.raw), "/** type1 */")
                    checkDocString(v2.rawComment.map(_.raw), "/** type2 */")
                    checkDocString(v3.rawComment.map(_.raw), "/** type3 */")
                case _: assert(False, "Incorrect structure inside object")

    @Test def defInnerClass =
        source =
            "\n      |object Foo {\n      |  def foo() = {\n      |    /** Innermost */\n      |    class Innermost\n      |  }\n      |}\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(o: ModuleDef)):
                match o.impl.body:
                case (foo: MemberDef) :: Nil: expectNoDocString(foo.rawComment.map(_.raw))
                case _: assert(False, "Incorrect structure inside object")

    @Test def withExtends =
        source =
            "\n      |trait Trait1\n      |/** Class1 */\n      |class Class1 extends Trait1\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(_, c: TypeDef)) as p:
                checkDocString(c.rawComment.map(_.raw), "/** Class1 */")

    @Test def overNL =
        source = "\n      |/** Class1 */\n      |\n      |class Class1\n      ".stripMargin
        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)) as p: checkDocString(c.rawComment.map(_.raw), "/** Class1 */")

    @Test def overComment =
        source = "\n      |/** Class1 */\n      |// foo\n      |class Class1\n      ".stripMargin
        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)) as p: checkDocString(c.rawComment.map(_.raw), "/** Class1 */")

    @Test def withAnnotation =
        source =
            "\n      |/** Class1 */\n      |@SerialVersionUID(1)\n      |class Class1\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)) as p: checkDocString(c.rawComment.map(_.raw), "/** Class1 */")

    @Test def withAnnotationOverComment =
        source =
            "\n      |/** Class1 */\n      |// foo\n      |@SerialVersionUID(1)\n      |class Class1\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)) as p: checkDocString(c.rawComment.map(_.raw), "/** Class1 */")

    @Test def nestedComment =
        source =
            "\n      |trait T {\n      |  /** Cheeky comment */\n      |}\n      |class C\n      ".stripMargin

        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(_, c: TypeDef)) as p:
                assert(
                    c.rawComment == `None`,
                    s"class C is not supposed to have a docstring ({c.rawComment.get}) in:{source}"
                )

    @Test def eofComment =
        source = "\n      |class C\n      |/** Cheeky comment */\n      ".stripMargin
        from .dotty.tools.dotc.ast.untpd import *
        checkFrontend(source):
            case PackageDef(_, Seq(c: TypeDef)) as p:
                assert(
                    c.rawComment == `None`,
                    s"class C is not supposed to have a docstring ({c.rawComment.get}) in:{source}"
                )
#[ End class ]#
