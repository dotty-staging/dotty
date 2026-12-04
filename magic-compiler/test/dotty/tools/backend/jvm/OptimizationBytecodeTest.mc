# package dotty.tools.backend.jvm
from .dotty import AsmConverters, DottyBytecodeTest
from .dotty.AsmConverters import instructionsFromMethod

trait OptimizationBytecodeTest extends DottyBytecodeTest:
    def escapeSource(fullSource: String): String =
        # for easier debugging via cleaner logs, only generate the escape method if it's actually used
        if fullSource.contains("escape"):
            "\n        |// Because our elimination of load-store pairs isn't amazing, we define escaping as a purely static function so there's no module/this load\n        |// The point of the tests with escaping is not to test exactly how escaping itself is compiled\n        |object escape { @noinline @annotation.static def apply(a: Any): Unit = ??? }\n        |class escape { }\n        |".stripMargin
        else: ""

    def assertEquivalence(expectedSource: String, actualSource: String, params: List[String] = Nil, genericParams: List[String] = Nil, returnType: String = "Int", extraMemberSources: List[String] = Nil, extraSource: String = ""): Unit =
        genParamsString = if genericParams.isEmpty: "" else: genericParams.mkString("[", ", ", "]")

        source =
            f"\n         |{extraSource}\n         |{escapeSource(expectedSource + actualSource + extraMemberSources.mkString("\n"))}\n         |final class Test {{\n         |  {extraMemberSources.mkString("\n  ")}\n         |  def actual{genParamsString}({params.mkString(", ")}): {returnType} = {{ {actualSource} }}\n         |  def expected{genParamsString}({params.mkString(", ")}): {returnType} = {{ {expectedSource} }}\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "actual")
            meth2 = getMethod(clsNode, "expected")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            assert(
                instructions1 == instructions2,
                "code was not properly optimized\n" + diffInstructions(instructions1, instructions2)
            )

    def assertCalls(allowedCalls: (String, String) => Boolean, body: String, params: List[String] = Nil, extraMemberSources: List[String] = Nil, returnType: String = "Int"): Unit =
        source =
            f"\n         |{escapeSource(body + extraMemberSources.mkString("\n"))}\n         |final class Test {{\n         |  {extraMemberSources.mkString("\n  ")}\n         |  def test({params.mkString(", ")}): {returnType} = {{ {body} }}\n         |}}\n         ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            meth = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(meth)
            for instr in instructions:
                match instr:
                case AsmConverters.Invoke(_, owner, name, _, _):
                    assert(
                        allowedCalls(owner, name),
                        s"Found invoke to {owner}.{name} in:\n{instructions.mkString("\n")}"
                    )
                case AsmConverters.InvokeDynamic(_, _, _, bsm, _):
                    assert(
                        allowedCalls(bsm.owner, bsm.name),
                        s"Found dynamic invoke to {bsm.owner}.{bsm.name} in:\n{instructions.mkString("\n")}"
                    )
                case _: ()

    object Calls:
        def none(clazz: String, meth: String): Boolean = False

        def noneToClasses(disallowedClasses: *String)(clazz: String, meth: String): Boolean =
            disallowedClasses.forall(c => not clazz.contains(c))

        def noBoxing: (String, String) => Boolean = noneToClasses("BoxesRunTime")

        def noneExcept(allowedCalls: *String)(clazz: String, meth: String): Boolean =
            allowedCalls.contains(meth)

    def isCall(cls: String, meth: String)(i: AsmConverters.Instruction) =
        match i:
        case (inv: AsmConverters.Invoke): inv.owner == cls and inv.name == meth
        case _: False
