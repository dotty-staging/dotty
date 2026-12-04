# package dotty.tools
# package dotc
# package parsing
from .ast.untpd import *
from .org.junit import Test

class StringInterpolationPositionTest extends ParserTest:
    val tq = "\"\"\""

    val program =
        s"\n    |class A {{\n    |  val expr = 42\n    |  val s0 = s\"string1\"\n    |  val s1 = s\"string1${{expr}}string2\"\n    |  val s2 = s\"string1${{expr}}string2${{expr}}string3\"\n    |  val s0m = s{tq}string1{tq}\n    |  val s1m = s{tq}string1${{expr}}string2{tq}\n    |  val s2m = s{tq}string1${{expr}}string2${{expr}}string3{tq}\n    |}}".stripMargin

    @Test def interpolationLiteralPosition: Unit =
        t = parseText(program)
        match t:
        case PackageDef(_, List(TypeDef(_, tpl: Template))):
            interpolations =
                tpl.body.collect:
                    case ValDef(_, _, InterpolatedString(_, int)): int

            lits =
                interpolations.flatten.flatMap:
                    case Literal(_) as l: List(l)
                    case Thicket(trees):
                        trees.collect:
                            case Literal(_) as l: l

            for lit in lits:
                val Literal(c) = lit
                for str in {{<List(c.value).collect { case str: String => str}>}}:
                    fromPos = program.substring(lit.span.start, lit.span.end)
                    assert(fromPos == str, s"{fromPos} == {str}")
