# package dotty.tools
# package dotc
# package transform
from .org.junit import Assert, Test
from .MegaPhase import *
from .ast import tpd
from .core.Constants import Constant
from .core.Contexts import Context

class TreeTransformerTest extends DottyTest:
    @Test def shouldReturnSameTreeIfUnchanged: Unit =
        checkCompile("typer", "class A{ val d = 1}"): (tree, context) =>
            witness val given_Context: Context = context

            class EmptyTransform extends MiniPhase:
                override def phaseName: String = "empty"
                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            transformer = new MegaPhase(Array(new EmptyTransform))
            transformed = transformer.transformUnit(tree)
            Assert.assertTrue("returns same tree if unmodified", tree `eq` transformed)

    # Disabled, awaiting resolution. @Test
    def canReplaceConstant: Unit =
        checkCompile("typer", "class A{ val d = 1}"): (tree, context) =>
            witness val given_Context: Context = context

            class ConstantTransform extends MiniPhase:
                override def transformLiteral(tree: tpd.Literal)(using Context): tpd.Tree = tpd.Literal(Constant(2))
                override def phaseName: String = "canReplaceConstant"
                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            transformer = new MegaPhase(Array(new ConstantTransform))
            transformed = transformer.transformUnit(tree)
            Assert.assertTrue(
                "returns same tree if unmodified",
                transformed.toString.contains("List(ValDef(Modifiers(,,List()),d,TypeTree[TypeRef(ThisType(module class scala),Int)],Literal(Constant(2)))")
            )

    @Test def canOverwrite: Unit =
        checkCompile("typer", "class A{ val d = 1}"): (tree, context) =>
            witness val given_Context: Context = context

            class Transformation extends MiniPhase:
                override def transformLiteral(tree: tpd.Literal)(using Context): tpd.Tree =
                    tpd.Literal(Constant(-1))

                override def phaseName: String = "canOverwrite"

                override def transformValDef(tree: tpd.ValDef)(using Context): tpd.ValDef =
                    Assert.assertTrue(
                        "transformation of children succeeded",
                        tree.rhs.toString == "Literal(Constant(-1))"
                    )
                    tpd.cpy.ValDef(tree)(rhs = tpd.Literal(Constant(2)))

                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            transformer = new MegaPhase(Array(new Transformation))
            tr = transformer.transformUnit(tree).toString
            Assert.assertTrue(
                "node can rewrite children",
                tr.contains("Literal(Constant(2))") and not tr.contains("Literal(Constant(-1))")
            )

    @Test def transformationOrder: Unit =
        checkCompile("typer", "class A{ val d = 1}"): (tree, context) =>
            witness val given_Context: Context = context

            class Transformation1 extends MiniPhase:
                override def phaseName: String = "transformationOrder1"

                override def transformLiteral(tree: tpd.Literal)(using Context): tpd.Tree =
                    Assert.assertTrue("correct constant", tree.const.toString == "Constant(1)")
                    tpd.cpy.Literal(tree)(Constant(-1))

                override def transformValDef(tree: tpd.ValDef)(using Context): tpd.ValDef =
                    Assert.assertTrue(
                        "transformation of children succeeded",
                        tree.rhs.toString == "Literal(Constant(-1))"
                    )
                    tpd.cpy.ValDef(tree)(rhs = tpd.Literal(Constant(2)))

                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            class Transformation2 extends MiniPhase:
                override def phaseName: String = "transformationOrder2"

                override def transformValDef(tree: tpd.ValDef)(using Context): tpd.ValDef =
                    Assert.assertTrue(
                        "transformation of children succeeded",
                        tree.rhs.toString == "Literal(Constant(2))"
                    )
                    tpd.cpy.ValDef(tree)(rhs = tpd.Literal(Constant(3)))

                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            transformer = new MegaPhase(Array(new Transformation1, new Transformation2))
            tr = transformer.transformUnit(tree).toString
            Assert.assertTrue("node can rewrite children", tr.contains("Literal(Constant(3))"))

    @Test def invocationCount: Unit =
        checkCompile("typer", "class A{ val d = 1}"): (tree, context) =>
            witness val given_Context: Context = context
            var transformed1 := 0

            class Transformation1 extends MiniPhase:
                override def phaseName: String = "invocationCount1"

                override def transformLiteral(tree: tpd.Literal)(using Context): tpd.Tree =
                    transformed1 += 1
                    Assert.assertTrue("correct constant", tree.const.toString == "Constant(1)")
                    tpd.cpy.Literal(tree)(Constant(-1))

                override def transformValDef(tree: tpd.ValDef)(using Context) =
                    transformed1 += 1
                    Assert.assertTrue(
                        "transformation of children succeeded",
                        tree.rhs.toString == "Literal(Constant(-3))"
                    )
                    tpd.cpy.ValDef(tree)(rhs = transformFollowing(tpd.Literal(Constant(2))))

                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            var transformed2 := 0

            class Transformation2 extends MiniPhase:
                var constantsSeen := 0
                override def phaseName: String = "invocationCount2"

                override def transformLiteral(tree: tpd.Literal)(using Context): tpd.Tree =
                    transformed2 += 1
                    match constantsSeen:
                    case 0: Assert.assertTrue("correct constant", tree.const.toString == "Constant(-1)")
                    case 1: Assert.assertTrue("correct constant", tree.const.toString == "Constant(2)")
                    case _: Assert.fail("to many constants seen")
                    constantsSeen += 1
                    tpd.cpy.Literal(tree)(Constant(-3))

                override def transformValDef(tree: tpd.ValDef)(using Context) =
                    transformed2 += 1
                    Assert.assertTrue(
                        "transformation of children succeeded",
                        tree.rhs.toString == "Literal(Constant(-3))"
                    )
                    transformFollowing(tpd.cpy.ValDef(tree)(rhs = tpd.Literal(Constant(3))))

                init(ctx.base, ctx.period.firstPhaseId, ctx.period.lastPhaseId)

            transformer = new MegaPhase(Array(new Transformation1, new Transformation2))
            tr = transformer.transformUnit(tree).toString
            Assert.assertTrue(
                "transformations aren't invoked multiple times",
                transformed1 == 2 and transformed2 == 3
            )
