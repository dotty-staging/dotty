# package dotty.tools.debug
from .com.sun.jdi import *
from .dotty.tools.io import *
from .dotty.tools.vulpix import TestFlags
from scala.jdk.CollectionConverters import *

class ExpressionEvaluator(sources: Map[String, JPath], options: Array[String], classPath: String, outputDir: JPath):
    private val compiler = ExpressionCompilerBridge()
    private var uniqueID: Int := 1
    private class EvaluationException(message: String, cause: InvocationException) extends Exception(message, cause)

    def evaluate(expression: String, thread: ThreadReference): Either[String, String] =
        """ returns the value of the evaluated expression or compiler errors"""
        # We evaluate the expression at the top frame of the stack
        frame = thread.frame(0)
        # Extract everything from the frame now because, as soon as we start using the thread
        # for remote execution, the frame becomes invalid
        localVariables = frame.visibleVariables.asScala.toSeq
        values = localVariables.map(frame.getValue)
        location = frame.location
        thisRef = frame.thisObject  # null in a static context
        compile(expression, location, localVariables).traverse: expressionClassName =>
            yield:
                # we don't need to create a new classloader because we compiled the expression class
                # in the same outputDir as main classes
                classLoader = location.declaringType.classLoader
                expressionClass = thread.loadClass(classLoader, expressionClassName)

                nameArray =
                    thread.createArray(
                        "java.lang.String",
                        localVariables.map(v => thread.virtualMachine.mirrorOf(v.name))
                    )

                valueArray = thread.createArray("java.lang.Object", values.map(thread.boxIfPrimitive))
                args = Seq(thisRef, nameArray, valueArray)
                exprRef = thread.newInstance(expressionClass, args)
                try:
                    output = thread.invoke[ObjectReference](exprRef, "evaluate", "()Ljava/lang/Object;", Seq.empty)
                    updateVariables(thread, valueArray)
                    thread.invoke[StringReference](output, "toString", "()Ljava/lang/String;", Seq.empty).value
                except EvaluationException as e:
                    # if expr.evaluate() throws an exception, we return exception.toString as the value
                    # to distinguish it from an evaluation error
                    # throwing an exception is a valid result of evaluation
                    e.getMessage
    end evaluate

    private def compile(expression: String, location: Location, localVariables: Seq[LocalVariable]): Either[String, String] =
        """ compiles the expression and returns the new expression class name to load, or compiler errors"""
        # We assume there is no 2 files with the same name
        sourceFile = sources(location.sourceName)
        packageName = getPackageName(location.declaringType)
        outputClassName = getUniqueClassName()
        errorBuilder = StringBuilder()

        config =
            new ExpressionCompilerConfig(
                packageName = packageName,
                outputClassName = outputClassName,
                breakpointLine = location.lineNumber,
                expression = expression,
                localVariables = localVariables.toSet.map(_.name).asJava,
                errorReporter = errorMsg => errorBuilder.append(errorMsg),
                testMode = True,
                oldSyntax = options.contains("-old-syntax")
            )

        success = compiler.run(outputDir, classPath, options, sourceFile, config)

        fullyQualifiedClassName =
            if packageName.isEmpty: outputClassName else: s"{packageName}.{outputClassName}"

        if success: Right(fullyQualifiedClassName) else: Left(errorBuilder.toString)
    end compile

    private def updateVariables(thread: ThreadReference, valueArray: ArrayReference): Unit =
        # the frame reference change after each remote execution
        def frame = thread.frame(0)
        frame.visibleVariables.asScala.toSeq.zip(valueArray.getValues.asScala).map: (variable, value) =>
            preparedValue =
                if variable.`type`.isInstanceOf[PrimitiveType]: thread.unboxIfPrimitive(value) else: value

            frame.setValue(variable, preparedValue)

    private def getPackageName(tpe: ReferenceType): String =
        tpe.name.split(c'.').dropRight(1).mkString(".")

    private def getUniqueClassName(): String =
        id = uniqueID
        uniqueID += 1
        "Expression" + id

    extension (thread: ThreadReference):
        private def boxIfPrimitive(value: Value): ObjectReference =
            match value:
            case (value: PrimitiveValue): box(value)
            case (ref: ObjectReference): ref

        private def unboxIfPrimitive(value: Value): Value =
            from .ExpressionEvaluator import unboxMethods
            match value:
            case (ref: ObjectReference) if unboxMethods.contains(ref.referenceType.name):
                val (methodName, sig) = unboxMethods(ref.referenceType.name)
                invoke(ref, methodName, sig, Seq.empty)
            case _: value

        private def box(value: PrimitiveValue): ObjectReference =
            val (className, sig) =
                match value:
                case (_: BooleanValue): ("java.lang.Boolean", "(Ljava/lang/String;)Ljava/lang/Boolean;")
                case (_: ByteValue): ("java.lang.Byte", "(Ljava/lang/String;)Ljava/lang/Byte;")
                case (_: CharValue): ("java.lang.Character", "(C)Ljava/lang/Character;")
                case (_: DoubleValue): ("java.lang.Double", "(Ljava/lang/String;)Ljava/lang/Double;")
                case (_: FloatValue): ("java.lang.Float", "(Ljava/lang/String;)Ljava/lang/Float;")
                case (_: IntegerValue): ("java.lang.Integer", "(Ljava/lang/String;)Ljava/lang/Integer;")
                case (_: LongValue): ("java.lang.Long", "(Ljava/lang/String;)Ljava/lang/Long;")
                case (_: ShortValue): ("java.lang.Short", "(Ljava/lang/String;)Ljava/lang/Short;")
            cls = getClass(className)

            args =
                match value:
                case (c: CharValue): Seq(c)
                case value: Seq(mirrorOf(value.toString))

            invokeStatic(cls, "valueOf", sig, args)

        private def createArray(arrayType: String, values: Seq[Value]): ArrayReference =
            arrayClass = getClass(arrayType)
            reflectArrayClass = loadClass(arrayClass.classLoader, "java.lang.reflect.Array")
            args = Seq(arrayClass.classObject, mirrorOf(values.size))
            sig = "(Ljava/lang/Class;I)Ljava/lang/Object;"
            arrayRef = invokeStatic[ArrayReference](reflectArrayClass, "newInstance", sig, args)
            arrayRef.setValues(values.asJava)
            arrayRef

        private def getClass(className: String): ClassType =
            """ Get the remote class if it is already loaded. Otherwise you should use loadClass."""
            thread.virtualMachine.classesByName(className).get(0).asInstanceOf[ClassType]

        private def loadClass(classLoader: ClassLoaderReference, className: String): ClassType =
            # Calling classLoader.loadClass would create useless class object which throws
            # ClassNotPreparedException. We use java.lang.Class.forName instead.
            classClass = getClass("java.lang.Class")
            args = Seq(mirrorOf(className), mirrorOf(True), classLoader)
            sig = "(Ljava/lang/String;ZLjava/lang/ClassLoader;)Ljava/lang/Class;"
            invokeStatic[ClassObjectReference](classClass, "forName", sig, args).reflectedType.asInstanceOf[ClassType]

        private def invokeStatic[T <: Value](cls: ClassType, methodName: String, sig: String, args: Seq[Value]): T =
            method = cls.methodsByName(methodName, sig).get(0)
            remotely(cls.invokeMethod(thread, method, args.asJava, ObjectReference.INVOKE_SINGLE_THREADED))

        # we assume there is a single constructor, otherwise we need to add sig as parameter
        private def newInstance(cls: ClassType, args: Seq[Value]): ObjectReference =
            constructor = cls.methodsByName("<init>").get(0)
            remotely(cls.newInstance(thread, constructor, args.asJava, ObjectReference.INVOKE_SINGLE_THREADED))

        private def invoke[T <: Value](ref: ObjectReference, methodName: String, sig: String, args: Seq[Value]): T =
            method = ref.referenceType.methodsByName(methodName, sig).get(0)
            remotely(ref.invokeMethod(thread, method, args.asJava, ObjectReference.INVOKE_SINGLE_THREADED))

        private def remotely[T <: Value](value: => Value): T =
            """ wrapper for safe remote execution:
               - it catches InvocationException to extract the message of the remote exception
               - it disables GC on the returned value
            """
            res =
                try: value
                except InvocationException as invocationException:
                    sig = "()Ljava/lang/String;"
                    message = invoke[StringReference](invocationException.exception, "toString", sig, List())
                    raise new EvaluationException(message.value, invocationException)

            # Prevent object created by the debugger to be garbage collected
            # In theory we should re-enable collection later to avoid memory leak
            # But maybe it is okay to have a few leaks in the tested debuggee
            match res:
            case (ref: ObjectReference): ref.disableCollection()
            case _: ()
            res.asInstanceOf[T]

        private def mirrorOf(value: String): StringReference = thread.virtualMachine.mirrorOf(value)
        private def mirrorOf(value: Int): IntegerValue = thread.virtualMachine.mirrorOf(value)
        private def mirrorOf(value: Boolean): BooleanValue = thread.virtualMachine.mirrorOf(value)
end ExpressionEvaluator

object ExpressionEvaluator:
    private val unboxMethods =
        Map(
            ("java.lang.Boolean", ("booleanValue", "()Z")),
            ("java.lang.Byte", ("byteValue", "()B")),
            ("java.lang.Character", ("charValue", "()C")),
            ("java.lang.Double", ("doubleValue", "()D")),
            ("java.lang.Float", ("floatValue", "()F")),
            ("java.lang.Integer", ("intValue", "()I")),
            ("java.lang.Long", ("longValue", "()J")),
            ("java.lang.Short", ("shortValue", "(S)"))
        )

    def apply(sources: Array[JFile], flags: TestFlags, classPath: String, outputDir: JFile): ExpressionEvaluator =
        sourceMap = sources.map(s => (s.getName, s.toPath)).toMap
        filteredOptions = flags.options.filterNot(_ == "-Ycheck:all")
        new ExpressionEvaluator(sourceMap, filteredOptions, classPath, outputDir.toPath)
