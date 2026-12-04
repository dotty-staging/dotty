# package dotty.tools.backend.jvm
from .dotty import DottyBytecodeTest
from .org.junit import Test
from .org.objectweb.asm.Opcodes import *
from scala.jdk.CollectionConverters import *

class InlineBytecodeTests extends DottyBytecodeTest:
    from .dotty.AsmConverters import *

    @Test def inlineUnit =
        source =
            "\n                 |class Foo {\n                 |  inline def foo: Int = 1\n                 |  inline def bar: Int = 1\n                 |\n                 |  def meth1: Unit = foo\n                 |  def meth2: Unit = bar\n                 |  def meth3: Unit = 1\n                 |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            meth1 = getMethod(clsNode, "meth1")
            meth2 = getMethod(clsNode, "meth2")
            meth3 = getMethod(clsNode, "meth3")
            instructions1 = instructionsFromMethod(meth1)
            instructions2 = instructionsFromMethod(meth2)
            instructions3 = instructionsFromMethod(meth3)
            assert(
                instructions1 == instructions3,
                "`foo` was not properly inlined in `meth1`\n" + diffInstructions(instructions1, instructions3)
            )
            assert(
                instructions2 == instructions3,
                "`bar` was not properly inlined in `meth2`\n" + diffInstructions(instructions2, instructions3)
            )

    @Test def inlineAssert =
        def mkSource(original: String, expected: String) =
            s"\n         |class Foo {{\n         |  def meth1: Unit = {original}\n         |  def meth2: Unit = {expected}\n         |}}\n         ".stripMargin

        sources =
            List(
                mkSource("assert(true)", "()"),
                mkSource("assert(true, ???)", "()"),
                mkSource("assert(false)", "scala.runtime.Scala3RunTime.assertFailed()")
            )

        for source in sources:
            checkBCode(source): dir =>
                clsIn = lookupClass(dir, "Foo.class")
                clsNode = loadClassNode(clsIn)
                meth1 = getMethod(clsNode, "meth1")
                meth2 = getMethod(clsNode, "meth2")
                instructions1 = instructionsFromMethod(meth1)
                instructions2 = instructionsFromMethod(meth2)
                assert(
                    instructions1 == instructions2,
                    "`assert` was not properly inlined in `meth1`\n" + diffInstructions(instructions1, instructions2)
                )

    @Test def i4947 =
        source =
            "class Foo {\n                   |  transparent inline def track[T](inline f: T): T = {\n                   |    foo(\"tracking\") // line 3\n                   |    f // line 4\n                   |  }\n                   |  def main(args: Array[String]): Unit = { // line 6\n                   |    track { // line 7\n                   |      foo(\"abc\") // line 8\n                   |      track { // line 9\n                   |        foo(\"inner\") // line 10\n                   |      }\n                   |    } // line 11\n                   |  }\n                   |  def foo(str: String): Unit = ()\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            track = clsNode.methods.asScala.find(_.name == "track")
            assert(track.isEmpty, "method `track` should have been erased")
            main = getMethod(clsNode, "main")
            instructions = instructionsFromMethod(main)

            expected =
                List(
                    Label(0),
                    LineNumber(3, Label(0)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(5),
                    LineNumber(8, Label(5)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "abc"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(10),
                    LineNumber(3, Label(10)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(15),
                    LineNumber(10, Label(15)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "inner"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Op(RETURN),
                    Label(21)
                )

            assert(
                instructions == expected,
                "`track` was not properly inlined in `main`\n" + diffInstructions(instructions, expected)
            )

    @Test def i4947b =
        source =
            "class Foo {\n                   |  transparent inline def track2[T](inline f: T): T = {\n                   |    foo(\"tracking2\") // line 3\n                   |    f // line 4\n                   |  }\n                   |  transparent inline def track[T](inline f: T): T = {\n                   |    foo(\"tracking\") // line 7\n                   |    track2 { // line 8\n                   |      f // line 9\n                   |    }\n                   |  }\n                   |  def main(args: Array[String]): Unit = { // line 12\n                   |    track { // line 13\n                   |      foo(\"abc\") // line 14\n                   |    }\n                   |  }\n                   |  def foo(str: String): Unit = ()\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            track = clsNode.methods.asScala.find(_.name == "track")
            assert(track.isEmpty, "method `track` should have been erased")
            track2 = clsNode.methods.asScala.find(_.name == "track2")
            assert(track2.isEmpty, "method `track2` should have been erased")
            main = getMethod(clsNode, "main")
            instructions = instructionsFromMethod(main)

            expected =
                List(
                    Label(0),
                    LineNumber(7, Label(0)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(5),
                    LineNumber(3, Label(5)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking2"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(10),
                    LineNumber(14, Label(10)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "abc"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Op(RETURN),
                    Label(16)
                )

            assert(
                instructions == expected,
                "`track` was not properly inlined in `main`\n" + diffInstructions(instructions, expected)
            )

    @Test def i4947c =
        source =
            "class Foo {\n                   |  transparent inline def track2[T](inline f: T): T = {\n                   |    foo(\"tracking2\") // line 3\n                   |    f // line 4\n                   |  }\n                   |  transparent inline def track[T](inline f: T): T = {\n                   |    track2 { // line 7\n                   |      foo(\"fgh\") // line 8\n                   |      f // line 9\n                   |    }\n                   |  }\n                   |  def main(args: Array[String]): Unit = { // line 12\n                   |    track { // line 13\n                   |      foo(\"abc\") // line 14\n                   |    }\n                   |  }\n                   |  def foo(str: String): Unit = ()\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            track = clsNode.methods.asScala.find(_.name == "track")
            assert(track.isEmpty, "method `track` should have been erased")
            track2 = clsNode.methods.asScala.find(_.name == "track2")
            assert(track2.isEmpty, "method `track2` should have been erased")
            main = getMethod(clsNode, "main")
            instructions = instructionsFromMethod(main)

            expected =
                List(
                    Label(0),
                    LineNumber(3, Label(0)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking2"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(5),
                    LineNumber(8, Label(5)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "fgh"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(10),
                    LineNumber(14, Label(10)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "abc"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Op(RETURN),
                    Label(16)
                )

            assert(
                instructions == expected,
                "`track` was not properly inlined in `main`\n" + diffInstructions(instructions, expected)
            )

    @Test def i4947d =
        source =
            "class Foo {\n                   |  transparent inline def track2[T](inline f: T): T = {\n                   |    foo(\"tracking2\") // line 3\n                   |    f // line 4\n                   |  }\n                   |  transparent inline def track[T](inline f: T): T = {\n                   |    track2 { // line 7\n                   |      track2 { // line 8\n                   |        f // line 9\n                   |      }\n                   |    }\n                   |  }\n                   |  def main(args: Array[String]): Unit = { // line 13\n                   |    track { // line 14\n                   |      foo(\"abc\") // line 15\n                   |    }\n                   |  }\n                   |  def foo(str: String): Unit = ()\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn, skipDebugInfo = False)
            track = clsNode.methods.asScala.find(_.name == "track")
            assert(track.isEmpty, "method `track` should have been erased")
            track2 = clsNode.methods.asScala.find(_.name == "track2")
            assert(track2.isEmpty, "method `track2` should have been erased")
            main = getMethod(clsNode, "main")
            instructions = instructionsFromMethod(main)

            expected =
                List(
                    Label(0),
                    LineNumber(3, Label(0)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking2"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(5),
                    LineNumber(3, Label(5)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "tracking2"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Label(10),
                    LineNumber(15, Label(10)),
                    VarOp(ALOAD, 0),
                    Ldc(LDC, "abc"),
                    Invoke(INVOKEVIRTUAL, "Foo", "foo", "(Ljava/lang/String;)V", False),
                    Op(RETURN),
                    Label(16)
                )

            assert(
                instructions == expected,
                "`track` was not properly inlined in `main`\n" + diffInstructions(instructions, expected)
            )

    # Testing that a is not boxed
    @Test def i4522 =
        source =
            "class Foo {\n                   |  def test: Int = {\n                   |    var a = 10\n                   |\n                   |    transparent inline def f() = {\n                   |      a += 1\n                   |    }\n                   |\n                   |    f()\n                   |    a\n                   |  }\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(IntOp(BIPUSH, 10), VarOp(ISTORE, 1), Incr(IINC, 1, 1), VarOp(ILOAD, 1), Op(IRETURN))
            assert(
                instructions == expected,
                "`f` was not properly inlined in `fun`\n" + diffInstructions(instructions, expected)
            )

    @Test def i6375 =
        source =
            "class Test:\n                   |  given Int = 0\n                   |  def f(): Int ?=> Boolean = true : (Int ?=> Boolean)\n                   |  transparent inline def g(): Int ?=> Boolean = true\n                   |  def test = g()\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)

            expected =
                List(
                    VarOp(ALOAD, 0),
                    Invoke(INVOKEVIRTUAL, "Test", "given_Int", "()I", False),
                    VarOp(ISTORE, 1),
                    Op(ICONST_1),
                    Op(IRETURN)
                )

            assert(
                instructions == expected,
                "`fg was not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def i6800a =
        source =
            "class Foo:\n                   |  inline def inlined(f: => Unit): Unit = f\n                   |  def test: Unit = inlined { println(\"\") }\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(Invoke(INVOKESTATIC, "Foo", "f$proxy1$1", "()V", False), Op(RETURN))
            assert(
                instructions == expected,
                "`inlined` was not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def i6800b =
        source =
            "class Foo:\n                   |  inline def printIfZero(x: Int): Unit = inline x match\n                   |    case 0 => println(\"zero\")\n                   |    case _ => ()\n                   |  def test: Unit = printIfZero(0)\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)

            expected =
                List(
                    Field(GETSTATIC, "scala/Predef$", "MODULE$", "Lscala/Predef$;"),
                    Ldc(LDC, "zero"),
                    Invoke(INVOKEVIRTUAL, "scala/Predef$", "println", "(Ljava/lang/Object;)V", False),
                    Op(RETURN)
                )

            assert(
                instructions == expected,
                "`printIfZero` was not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def i9246 =
        source =
            "class Foo:\n                   |  inline def check(v:Double): Unit = if(v==0) throw new Exception()\n                   |  inline def divide(v: Double, d: Double): Double = { check(d); v / d }\n                   |  def test =  divide(10,2)\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(Ldc(LDC, 5.0), Op(DRETURN))
            assert(
                instructions == expected,
                "`divide` was not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def finalVals =
        source =
            "class Test:\n                   |  final val a = 1 // should be inlined but not erased\n                   |  inline val b = 2 // should be inlined and erased\n                   |  def test: Int = a + b\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(Op(ICONST_3), Op(IRETURN))
            assert(
                instructions == expected,
                "`a and b were not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )
            methods = clsNode.methods.asScala.toList.map(_.name)
            assert(methods == List("<init>", "a", "test"), clsNode.methods.asScala.toList.map(_.name))

    @Test def i9466 =
        source =
            "class Test:\n                   |  inline def i(inline f: Int => Boolean): String =\n                   |   if f(34) then \"a\"\n                   |   else \"b\"\n                   |  def test = i(f = _ == 34)\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(Ldc(LDC, "a"), Op(ARETURN))
            assert(
                instructions == expected,
                "`i was not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def beta_reduce_under_block =
        source =
            "class Test:\n                   |  def test =\n                   |    {\n                   |      val a = 3\n                   |      (i: Int) => i + a\n                   |    }.apply(2)\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)

            expected =
                List(Op(ICONST_3), VarOp(ISTORE, 1), Op(ICONST_2), VarOp(ILOAD, 1), Op(IADD), Op(IRETURN))

            assert(
                instructions == expected,
                "`i was not properly beta-reduced in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def beta_reduce_polymorphic_function =
        source =
            "class Test:\n                   |  def test =\n                   |    ([Z] => (arg: Z) => { val a: Z = arg; a }).apply[Int](2)\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(Op(ICONST_2), VarOp(ISTORE, 1), VarOp(ILOAD, 1), Op(IRETURN))
            assert(
                instructions == expected,
                "`i was not properly beta-reduced in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def beta_reduce_function_of_opaque_types =
        source =
            "object foo:\n                   |  opaque type T = Int\n                   |  inline def apply(inline op: T => T): T = op(2)\n                   |\n                   |class Test:\n                   | def test = foo { n => n }\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)

            expected =
                List(
                    Field(GETSTATIC, "foo$", "MODULE$", "Lfoo$;"),
                    VarOp(ASTORE, 1),
                    VarOp(ALOAD, 1),
                    VarOp(ASTORE, 2),
                    Op(ICONST_2),
                    Op(IRETURN)
                )

            assert(
                instructions == expected,
                "`i was not properly beta-reduced in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def i9456 =
        source =
            "class Foo {\n                   |  def test: Int = inline2(inline1(2.+))\n                   |\n                   |  inline def inline1(inline f: Int => Int): Int => Int = i => f(1)\n                   |\n                   |  inline def inline2(inline f: Int => Int): Int = f(2) + 3\n                   |}\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Foo.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(IntOp(BIPUSH, 6), Op(IRETURN))
            assert(
                instructions == expected,
                "`f` was not properly inlined in `fun`\n" + diffInstructions(instructions, expected)
            )

    @Test def any_eq_specialization =
        source =
            "class Test:\n                   |  inline def eql(x: Any, y: Any) = x == y\n                   |\n                   |  def testAny(x: Any, y: Any) = eql(x, y)\n                   |  def testAnyExpected(x: Any, y: Any) = x == y\n                   |\n                   |  def testBoolean(x: Boolean, y: Boolean) = eql(x, y)\n                   |  def testBooleanExpected(x: Boolean, y: Boolean) = x == y\n                   |\n                   |  def testByte(x: Byte, y: Byte) = eql(x, y)\n                   |  def testByteExpected(x: Byte, y: Byte) = x == y\n                   |\n                   |  def testShort(x: Short, y: Short) = eql(x, y)\n                   |  def testShortExpected(x: Short, y: Short) = x == y\n                   |\n                   |  def testInt(x: Int, y: Int) = eql(x, y)\n                   |  def testIntExpected(x: Int, y: Int) = x == y\n                   |\n                   |  def testLong(x: Long, y: Long) = eql(x, y)\n                   |  def testLongExpected(x: Long, y: Long) = x == y\n                   |\n                   |  def testFloat(x: Float, y: Float) = eql(x, y)\n                   |  def testFloatExpected(x: Float, y: Float) = x == y\n                   |\n                   |  def testDouble(x: Double, y: Double) = eql(x, y)\n                   |  def testDoubleExpected(x: Double, y: Double) = x == y\n                   |\n                   |  def testChar(x: Char, y: Char) = eql(x, y)\n                   |  def testCharExpected(x: Char, y: Char) = x == y\n                   |\n                   |  def testUnit(x: Unit, y: Unit) = eql(x, y)\n                   |  def testUnitExpected(x: Unit, y: Unit) = x == y\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            for cls in List("Boolean", "Byte", "Short", "Int", "Long", "Float", "Double", "Char", "Unit"):
                meth1 = getMethod(clsNode, s"test{cls}")
                meth2 = getMethod(clsNode, s"test{cls}Expected")
                instructions1 = instructionsFromMethod(meth1)
                instructions2 = instructionsFromMethod(meth2)
                assert(
                    instructions1 == instructions2,
                    s"`==` was not properly specialized when inlined in `test{cls}`\n" + diffInstructions(instructions1, instructions2)
                )

    @Test def any_neq_specialization =
        source =
            "class Test:\n                   |  inline def neql(x: Any, y: Any) = x != y\n                   |\n                   |  def testAny(x: Any, y: Any) = neql(x, y)\n                   |  def testAnyExpected(x: Any, y: Any) = x != y\n                   |\n                   |  def testBoolean(x: Boolean, y: Boolean) = neql(x, y)\n                   |  def testBooleanExpected(x: Boolean, y: Boolean) = x != y\n                   |\n                   |  def testByte(x: Byte, y: Byte) = neql(x, y)\n                   |  def testByteExpected(x: Byte, y: Byte) = x != y\n                   |\n                   |  def testShort(x: Short, y: Short) = neql(x, y)\n                   |  def testShortExpected(x: Short, y: Short) = x != y\n                   |\n                   |  def testInt(x: Int, y: Int) = neql(x, y)\n                   |  def testIntExpected(x: Int, y: Int) = x != y\n                   |\n                   |  def testLong(x: Long, y: Long) = neql(x, y)\n                   |  def testLongExpected(x: Long, y: Long) = x != y\n                   |\n                   |  def testFloat(x: Float, y: Float) = neql(x, y)\n                   |  def testFloatExpected(x: Float, y: Float) = x != y\n                   |\n                   |  def testDouble(x: Double, y: Double) = neql(x, y)\n                   |  def testDoubleExpected(x: Double, y: Double) = x != y\n                   |\n                   |  def testChar(x: Char, y: Char) = neql(x, y)\n                   |  def testCharExpected(x: Char, y: Char) = x != y\n                   |\n                   |  def testUnit(x: Unit, y: Unit) = neql(x, y)\n                   |  def testUnitExpected(x: Unit, y: Unit) = x != y\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            for cls in List("Boolean", "Byte", "Short", "Int", "Long", "Float", "Double", "Char", "Unit"):
                meth1 = getMethod(clsNode, s"test{cls}")
                meth2 = getMethod(clsNode, s"test{cls}Expected")
                instructions1 = instructionsFromMethod(meth1)
                instructions2 = instructionsFromMethod(meth2)
                assert(
                    instructions1 == instructions2,
                    s"`!=` was not properly specialized when inlined in `test{cls}`\n" + diffInstructions(instructions1, instructions2)
                )

    @Test def beta_reduce_elide_unit_binding =
        source =
            "class Test:\n                   |  def test = ((u: Unit) => u).apply(())\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)
            expected = List(Op(RETURN))
            assert(
                instructions == expected,
                "`i was not properly beta-reduced in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def inline_match_scrutinee_with_side_effect =
        source =
            "class Test:\n                   |  inline def inlineTest(): Int =\n                   |    inline {\n                   |      println(\"scrutinee\")\n                   |      (1, 2)\n                   |    } match\n                   |      case (e1, e2) => e1 + e2\n                   |\n                   |  def test: Int = inlineTest()\n                 ".stripMargin

        checkBCode(source): dir =>
            clsIn = lookupClass(dir, "Test.class")
            clsNode = loadClassNode(clsIn)
            fun = getMethod(clsNode, "test")
            instructions = instructionsFromMethod(fun)

            expected =
                List(
                    Field(GETSTATIC, "scala/Predef$", "MODULE$", "Lscala/Predef$;"),
                    Ldc(LDC, "scrutinee"),
                    Invoke(INVOKEVIRTUAL, "scala/Predef$", "println", "(Ljava/lang/Object;)V", False),
                    Op(ICONST_3),
                    Op(IRETURN)
                )

            assert(
                instructions == expected,
                "`i was not properly inlined in `test`\n" + diffInstructions(instructions, expected)
            )

    @Test def i25091_indirectInlineOverride =
        source =
            "trait Settings:\n                   |  inline def switch: Boolean = true\n                   |\n                   |trait Inner:\n                   |  def switch: Boolean\n                   |  inline def go1: String = inline if switch then \"Yes\" else \"No\"\n                   |  def go2: String = if switch then \"Yes\" else \"No\"\n                   |\n                   |class Outer extends Inner, Settings\n                   |\n                   |class Outer2 extends Outer\n                 ".stripMargin

        checkBCode(source): dir =>
            cls = lookupClass(dir, "Outer.class")
            clsNode = loadClassNode(cls)
            switchMethod = getMethod(clsNode, "switch")
            instructions = instructionsFromMethod(switchMethod)
            expected = List(Op(ICONST_1), Op(IRETURN))
            assert(
                instructions == expected,
                "indirectly overriding inline method `switch` was not retained with a concrete body in `Outer`\n" + diffInstructions(instructions, expected)
            )
            cls2 = lookupClass(dir, "Outer2.class")
            cls2Node = loadClassNode(cls2)
            switchInOuter2 = cls2Node.methods.asScala.find(_.name == "switch")
            assert(
                switchInOuter2.isEmpty,
                "method `switch` should not have been redundantly copied to `Outer2`"
            )
