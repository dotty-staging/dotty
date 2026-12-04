# package dotty
from .dotty.tools.dotc import Compiler
from .dotty.tools.dotc.core.Comments import ContextDoc, ContextDocstrings
from .dotty.tools.dotc.core.Contexts import Context, ContextBase, ctx
from .dotty.tools.vulpix import TestConfiguration
from .org.objectweb import asm
from .org.objectweb.asm import *
from .org.objectweb.asm.tree import *
from .dotty.tools import io
from .dotty.tools.io import AbstractFile
from scala.jdk.CollectionConverters import *
from java.io import InputStream
from .org.junit.Assert import *

trait DottyBytecodeTest:
    from .AsmNode import *
    from .AsmConverters import *
    from .DottyBytecodeTest import *

    #[protected]# object Opcode:
        val newarray = 188
        val anewarray = 189
        val multianewarray = 197
        val boolean = 4
        val char = 5
        val float = 6
        val double = 7
        val byte = 8
        val short = 9
        val int = 10
        val long = 11
        val boxedUnit = "scala/runtime/BoxedUnit"
        val javaString = "java/lang/String"

    open def initCtx =
        ctx0 = (new ContextBase).initialCtx.fresh
        outputDir = io.virtualDirectory("<DottyBytecodeTest output>")
        ctx0.setSetting(ctx0.settings.silentWarnings, True)
        ctx0.setSetting(ctx0.settings.classpath, TestConfiguration.basicClasspath)
        ctx0.setProperty(ContextDoc, new ContextDocstrings)
        ctx0.setSetting(ctx0.settings.outputDir, outputDir)

    def checkBCode(scalaSource: String)(checkOutput: AbstractFile => Unit): Unit =
        checkBCode(List(scalaSource))(checkOutput)

    def checkBCode(scalaSources: List[String], javaSources: List[String] = Nil)(checkOutput: AbstractFile => Unit): Unit =
        """ Checks source code from raw strings"""
        witness val given_Context: Context = initCtx
        compiler = new Compiler
        run = compiler.newRun
        compiler.newRun.compileFromStrings(scalaSources, javaSources)
        checkOutput(ctx.settings.outputDir.value)

    def compileCode(scalaSources: List[String], javaSources: List[String] = Nil): AbstractFile =
        witness val given_Context: Context = initCtx
        compiler = new Compiler
        run = compiler.newRun
        compiler.newRun.compileFromStrings(scalaSources, javaSources)
        ctx.settings.outputDir.value

    def getGeneratedClassfiles(outDir: AbstractFile): List[(String, Array[Byte])] =
        from scala.collection.mutable import ListBuffer

        def files(dir: AbstractFile): List[(String, Array[Byte])] =
            res = ListBuffer.empty[(String, Array[Byte])]
            for f in dir.iterator:
                if (not f.isDirectory): res += (f.name, f.toByteArray)
                else if (f.name != "." and f.name != ".."): res ++= files(f)
            res.toList

        files(outDir)

    #[protected]# def lookupClass(dir: AbstractFile, name: String): InputStream =
        dir.lookupName(name, directory = False).nn.input

    #[protected]# def loadClassNode(input: InputStream, skipDebugInfo: Boolean = True): ClassNode =
        cr = new ClassReader(input)
        cn = new ClassNode
        cr.accept(cn, if (skipDebugInfo): ClassReader.SKIP_DEBUG else: 0)
        cn

    open def findClass(cls: String, dir: AbstractFile) =
        """ Finds a class with `cls` as name in `dir`, throws if it can't find it"""
        clsIn = lookupClass(dir, s"{cls}.class")
        clsNode = loadClassNode(clsIn)
        assert(clsNode.name == cls, s"inspecting wrong class: {clsNode.name}")
        clsNode

    #[protected]# def getMethod(classNode: ClassNode, name: String): MethodNode =
        classNode.methods.asScala.find(_.name == name) `getOrElse` sys.error(s"Didn't find method '{name}' in class '{classNode.name}'")

    #[protected]# def hasInstanceOfInsideBlock(tcb: TryCatchBlockNode, exName: String) =
        from .dotty.tools.backend.jvm import BCodeUtils

        def rec(node: AbstractInsnNode): Boolean =
            match BCodeUtils.nextExecutableInstruction(node):
            case Some(node: TypeInsnNode):
                (node.getOpcode == Opcodes.INSTANCEOF and node.desc == exName) or rec(node)
            case Some(node): rec(node)
            case `None`: False

        rec(tcb.start)

    #[protected]# def getField(classNode: ClassNode, name: String): FieldNode =
        classNode.fields.asScala.find(_.name == name) `getOrElse` sys.error(s"Didn't find field '{name}' in class '{classNode.name}'")

    def getInstructions(c: ClassNode, name: String): List[Instruction] =
        instructionsFromMethod(getMethod(c, name))

    def assertSameCode(method: MethodNode, expected: List[Instruction]): Unit =
        assertSameCode(instructionsFromMethod(method).dropNonOp, expected)

    def assertSameCode(actual: List[Instruction], expected: List[Instruction]): Unit =
        assert(actual === expected, "\n" + diffInstructions(actual, expected))

    def assertInvoke(m: MethodNode, receiver: String, method: String): Unit =
        assertInvoke(instructionsFromMethod(m), receiver, method)

    def assertInvoke(l: List[Instruction], receiver: String, method: String): Unit =
        assert(local:
            l.exists:
                case Invoke(_, `receiver`, `method`, _, _): True
                case _: False
        , l.stringLines)

    def assertNoInvoke(m: MethodNode, receiver: String, method: String): Unit =
        assertNoInvoke(instructionsFromMethod(m), receiver, method)

    def assertNoInvoke(l: List[Instruction], receiver: String, method: String): Unit =
        assert(local:
            not:
                l.exists:
                    case Invoke(_, `receiver`, `method`, _, _): True
                    case _: False
        , s"Found unexpected invoke of {receiver}.{method} in:\n{l.stringLines}")

    def diffInstructions(isa: List[Instruction], isb: List[Instruction]): String =
        len = Math.max(isa.length, isb.length)
        sb = new StringBuilder
        if (len > 0):
            width = isa.map(_.toString.length).max
            lineWidth = len.toString.length
            (1 `to` len).foreach: line =>
                isaPadded = isa.map(_.toString) `orElse` LazyList.continually("")
                isbPadded = isb.map(_.toString) `orElse` LazyList.continually("")
                a = isaPadded(line - 1)
                b = isbPadded(line - 1)
                sb `append` (s"{line}{" " * (lineWidth - line.toString.length)} {if (a == b): "==" else: "<>"} {a}{" " * (width - a.length)} | {b}\n")
        sb.toString

    def verifySwitch(method: MethodNode, shouldFail: Boolean = False, debug: Boolean = False): Boolean =
        """************************** Comparison Methods ***************************"""
        instructions = instructionsFromMethod(method)

        succ =
            instructions.collect:
                case (x: TableSwitch): x
                case (x: LookupSwitch): x
            .length > 0

        if (debug or not succ and not shouldFail or succ and shouldFail):
            instructions.foreach(Console.err.println)
        succ and not shouldFail or shouldFail and not succ

    def sameBytecode(methA: MethodNode, methB: MethodNode) =
        isa = instructionsFromMethod(methA)
        isb = instructionsFromMethod(methB)
        assert(isa == isb, s"Bytecode wasn't same:\n{diffInstructions(isa, isb)}")

    def similarBytecode(methA: MethodNode, methB: MethodNode, similar: (List[Instruction], List[Instruction]) => Boolean) =
        isa = instructionsFromMethod(methA)
        isb = instructionsFromMethod(methB)
        assert(
            similar(isa, isb),
            s"|Bytecode wasn't similar according to the provided predicate:\n          |{diffInstructions(isa, isb)}".stripMargin
        )

    def sameMethodAndFieldSignatures(clazzA: ClassNode, clazzB: ClassNode) =
        sameCharacteristics(clazzA, clazzB)(_.characteristics)

    def sameMethodAndFieldDescriptors(clazzA: ClassNode, clazzB: ClassNode): Unit =
        """Same as sameMethodAndFieldSignatures, but ignoring generic signatures.
           This allows for methods which receive the same descriptor but differing
           generic signatures. In particular, this happens with value classes, which
           get a generic signature where a method written in terms of the underlying
           values does not.
        """
        val (succ, msg) = sameCharacteristics(clazzA, clazzB)(_.erasedCharacteristics)
        assert(succ, msg)

    private def sameCharacteristics(clazzA: ClassNode, clazzB: ClassNode)(f: AsmNode[?] => String): (Boolean, String) =
        ms1 = clazzA.fieldsAndMethods.toIndexedSeq
        ms2 = clazzB.fieldsAndMethods.toIndexedSeq
        name1 = clazzA.name
        name2 = clazzB.name
        if (ms1.length != ms2.length): (False, s"Different member counts in {name1} and {name2}")
        else:
            msg = new StringBuilder

            success =
                ms1.lazyZip(ms2).forall: (m1, m2) =>
                    c1 = f(m1)
                    c2 = f(m2).replace(name2, name1)
                    if (c1 == c2): msg `append` (s"[ok] {m1}")
                    else: msg `append` (s"[fail]\n  in {name1}: {c1}\n  in {name2}: {c2}")
                    c1 == c2

            (success, msg.toString)

    def correctNumberOfNullChecks(expectedChecks: Int, insnList: InsnList) =
        def isNullCheck(node: asm.tree.AbstractInsnNode): Boolean =
            """ Is given instruction a null check?

                This will detect direct null comparison as in
                  if (x == null) ...
                and not indirect as in
                  val foo = null
                  if (x == foo) ...
            """
            opcode = node.getOpcode
            (opcode == asm.Opcodes.IFNULL) or (opcode == asm.Opcodes.IFNONNULL)

        actualChecks = insnList.iterator.asScala.count(isNullCheck)
        assert(
            expectedChecks == actualChecks,
            s"Wrong number of null checks ({actualChecks}), expected: {expectedChecks}"
        )

    def assertBoxing(nodeName: String, methods: java.lang.Iterable[MethodNode])(using source: String): Unit =
        methods.asScala.find(_.name == nodeName).map: node =>
            val (ins, boxed) = boxingInstructions(node)
            if (not boxed): fail("No boxing in:\n" + boxingError(ins, source))
        .getOrElse(fail("Could not find constructor for object `Test`"))

    private def boxingError(ins: List[?], source: String) =
        s"|----------------------------------\n        |{ins.mkString("\n")}\n        |----------------------------------\n        |From code:\n        |{source}\n        |----------------------------------".stripMargin

    #[protected]# def assertNoBoxing(nodeName: String, methods: java.lang.Iterable[MethodNode])(using source: String): Unit =
        methods.asScala.find(_.name == nodeName).map: node =>
            val (ins, boxed) = boxingInstructions(node)
            if (boxed): fail(boxingError(ins, source))
        .getOrElse(fail("Could not find constructor for object `Test`"))

    #[protected]# def boxingInstructions(method: MethodNode): (List[?], Boolean) =
        ins = instructionsFromMethod(method)

        boxed =
            ins.exists:
                case Invoke(op, owner, name, desc, itf):
                    owner.toLowerCase.contains("box") or name.toLowerCase.contains("box")
                case _: False

        (ins, boxed)

    #[protected]# def hasInvokeStatic(method: MethodNode): Boolean =
        ins = instructionsFromMethod(method)
        ins.exists:
            case Invoke(op, owner, name, desc, itf): op == 184
            case _: False

object DottyBytecodeTest:
    extension [T](l: List[T]) def stringLines = l.mkString("\n")
