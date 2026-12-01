# package dotty.tools.debug
from .dotty.tools.dotc.ast.tpd import *
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.NameKinds import QualifiedInfo
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.core import Phases
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.TypeErasure import ErasedValueType
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc import report
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc.transform import ValueClasses

private class ResolveReflectEval(config: ExpressionCompilerConfig, expressionStore: ExpressionStore) extends MiniPhase:
    """This phase transforms every reflectEval call to an actual method call that performs reflection.
       Specifically it does:
         - encode symbols to Java
         - box and unbox value classes where necessary
         - box and unbox captured variables where necessary
         - evaluate by-name params where necessary
         - resolve captured variables and check they are available (they may not be captured at runtime)

       Before:
         this.reflectEval(a, "ReflectEvalStrategy.MethodCall(m)", args)

       After:
         this.callMethod(a, "example.A", "m", ["ArgType1", "ArgType2"], "ResType", args)
    """
    private val reflectEvalName = termName("reflectEval")
    private val elemName = termName("elem")
    override def phaseName: String = ResolveReflectEval.name

    override def transformTypeDef(tree: TypeDef)(using Context): Tree =
        ExpressionTransformer.transform(tree)

    object ExpressionTransformer extends TreeMap:
        override def transform(tree: Tree)(using Context): Tree =
            match tree:
            case (tree: DefDef) if tree.symbol == config.evaluateMethod:
                # unbox the result of the `evaluate` method if it is a value class
                gen =
                    new Gen(Apply(
                        Select(This(config.expressionClass), reflectEvalName),
                        List(nullLiteral, nullLiteral, nullLiteral)
                    ))

                rhs = gen.unboxIfValueClass(expressionStore.symbol.nn, transform(tree.rhs))
                cpy.DefDef(tree)(rhs = rhs)
            case (reflectEval: Apply) if isReflectEval(reflectEval.fun.symbol):
                val qualifier :: _ :: argsTree :: Nil = (reflectEval.args.map(transform): @unchecked)
                args = argsTree.asInstanceOf[JavaSeqLiteral].elems
                gen = new Gen(reflectEval)
                match tree.attachment(ReflectEvalStrategy):
                case ReflectEvalStrategy.This(cls): gen.getThisObject
                case ReflectEvalStrategy.LocalOuter(cls): gen.getLocalValue("$outer")
                case ReflectEvalStrategy.Outer(outerCls): gen.getOuter(qualifier, outerCls)
                case ReflectEvalStrategy.LocalValue(variable, isByName):
                    variableName = JavaEncoding.encode(variable.name)
                    rawLocalValue = gen.getLocalValue(variableName)
                    localValue = if isByName: gen.evaluateByName(rawLocalValue) else: rawLocalValue
                    derefLocalValue = gen.derefCapturedVar(localValue, variable)
                    gen.boxIfValueClass(variable, derefLocalValue)
                case ReflectEvalStrategy.LocalValueAssign(variable):
                    value = gen.unboxIfValueClass(variable, args.head)
                    typeSymbol = variable.info.typeSymbol.asType
                    variableName = JavaEncoding.encode(variable.name)
                    match JavaEncoding.encode(typeSymbol):
                    case s"scala.runtime.{_}Ref":
                        elemField = typeSymbol.info.decl(elemName).symbol
                        gen.setField(tree)(gen.getLocalValue(variableName), elemField.asTerm, value)
                    case _: gen.setLocalValue(variableName, value)
                case ReflectEvalStrategy.ClassCapture(variable, cls, isByName):
                    rawCapture =
                        gen.getClassCapture(tree)(qualifier, variable.name, cls).getOrElse:
                            report.error(s"No capture found for {variable} in {cls}", tree.srcPos)
                            ref(defn.Predef_undefined)

                    capture = if isByName: gen.evaluateByName(rawCapture) else: rawCapture
                    capturedValue = gen.derefCapturedVar(capture, variable)
                    gen.boxIfValueClass(variable, capturedValue)
                case ReflectEvalStrategy.ClassCaptureAssign(variable, cls):
                    capture =
                        gen.getClassCapture(tree)(qualifier, variable.name, cls).getOrElse:
                            report.error(s"No capture found for {variable} in {cls}", tree.srcPos)
                            ref(defn.Predef_undefined)

                    value = gen.unboxIfValueClass(variable, args.head)
                    typeSymbol = variable.info.typeSymbol
                    elemField = typeSymbol.info.decl(elemName).symbol
                    gen.setField(tree)(capture, elemField.asTerm, value)
                case ReflectEvalStrategy.MethodCapture(variable, method, isByName):
                    rawCapture =
                        gen.getMethodCapture(method, variable.name).getOrElse:
                            report.error(s"No capture found for {variable} in {method}", tree.srcPos)
                            ref(defn.Predef_undefined)

                    capture = if isByName: gen.evaluateByName(rawCapture) else: rawCapture
                    capturedValue = gen.derefCapturedVar(capture, variable)
                    gen.boxIfValueClass(variable, capturedValue)
                case ReflectEvalStrategy.MethodCaptureAssign(variable, method):
                    capture =
                        gen.getMethodCapture(method, variable.name).getOrElse:
                            report.error(s"No capture found for {variable} in {method}", tree.srcPos)
                            ref(defn.Predef_undefined)

                    value = gen.unboxIfValueClass(variable, args.head)
                    typeSymbol = variable.info.typeSymbol
                    elemField = typeSymbol.info.decl(elemName).symbol
                    gen.setField(tree)(capture, elemField.asTerm, value)
                case ReflectEvalStrategy.StaticObject(obj): gen.getStaticObject(obj)
                case ReflectEvalStrategy.Field(field, isByName):
                    # if the field is lazy, if it is private in a value class or a trait
                    # then we must call the getter method
                    fieldValue =
                        if field.`is`(Lazy) or field.owner.isValueClass or field.owner.`is`(Trait):
                            gen.callMethod(tree)(qualifier, field.getter.asTerm, Nil)
                        else:
                            rawValue = gen.getField(tree)(qualifier, field)
                            if isByName: gen.evaluateByName(rawValue) else: rawValue

                    gen.boxIfValueClass(field, fieldValue)
                case ReflectEvalStrategy.FieldAssign(field):
                    arg = gen.unboxIfValueClass(field, args.head)
                    if field.owner.`is`(Trait): gen.callMethod(tree)(qualifier, field.setter.asTerm, List(arg))
                    else: gen.setField(tree)(qualifier, field, arg)
                case ReflectEvalStrategy.MethodCall(method): gen.callMethod(tree)(qualifier, method, args)
                case ReflectEvalStrategy.ConstructorCall(ctor, cls):
                    gen.callConstructor(tree)(qualifier, ctor, args)
            case _: super.transform(tree)

    private def isReflectEval(symbol: Symbol)(using Context): Boolean =
        symbol.name == reflectEvalName and symbol.owner == config.expressionClass

    open class Gen(reflectEval: Apply)(using Context):
        private val expressionThis = reflectEval.fun.asInstanceOf[Select].qualifier

        open def derefCapturedVar(tree: Tree, term: TermSymbol): Tree =
            typeSymbol = term.info.typeSymbol.asType
            match JavaEncoding.encode(typeSymbol):
            case s"scala.runtime.{_}Ref":
                elemField = typeSymbol.info.decl(elemName).symbol
                getField(tree)(tree, elemField.asTerm)
            case _: tree

        open def boxIfValueClass(term: TermSymbol, tree: Tree): Tree =
            match getErasedValueType(atPhase(Phases.elimErasedValueTypePhase)(term.info)):
            case Some(erasedValueType): boxValueClass(erasedValueType.tycon.typeSymbol.asClass, tree)
            case `None`: tree

        open def boxValueClass(valueClass: ClassSymbol, tree: Tree): Tree =
            # qualifier is null: a value class cannot be nested into a class
            ctor = valueClass.primaryConstructor.asTerm
            callConstructor(tree)(nullLiteral, ctor, List(tree))

        open def unboxIfValueClass(term: TermSymbol, tree: Tree): Tree =
            match getErasedValueType(atPhase(Phases.elimErasedValueTypePhase)(term.info)):
            case Some(erasedValueType): unboxValueClass(tree, erasedValueType)
            case `None`: tree

        private def getErasedValueType(tpe: Type): Option[ErasedValueType] =
            match tpe:
            case (tpe: ErasedValueType): Some(tpe)
            case (tpe: MethodOrPoly): getErasedValueType(tpe.resultType)
            case tpe: `None`

        private def unboxValueClass(tree: Tree, tpe: ErasedValueType): Tree =
            cls = tpe.tycon.typeSymbol.asClass
            unboxMethod = ValueClasses.valueClassUnbox(cls).asTerm
            callMethod(tree)(tree, unboxMethod, Nil)

        open def getThisObject: Tree = Apply(Select(expressionThis, termName("getThisObject")), Nil)

        open def getLocalValue(name: String): Tree =
            Apply(Select(expressionThis, termName("getLocalValue")), List(Literal(Constant(name))))

        open def setLocalValue(name: String, value: Tree): Tree =
            Apply(Select(expressionThis, termName("setLocalValue")), List(Literal(Constant(name)), value))

        open def getOuter(qualifier: Tree, outerCls: ClassSymbol): Tree =
            Apply(
                Select(expressionThis, termName("getOuter")),
                List(qualifier, Literal(Constant(JavaEncoding.encode(outerCls))))
            )

        open def getClassCapture(tree: Tree)(qualifier: Tree, originalName: Name, cls: ClassSymbol): Option[Tree] =
            cls.info.decls.iterator.filter(term => term.isField).find: field =>
                match field.name:
                case DerivedName(underlying, _) if field.`is`(Private): underlying == originalName
                case DerivedName(DerivedName(_, info: QualifiedInfo), _): info.name == originalName
                case _: False
            .map(field => getField(tree: Tree)(qualifier, field.asTerm))

        open def getMethodCapture(method: TermSymbol, originalName: TermName): Option[Tree] =
            methodType = method.info.asInstanceOf[MethodType]
            methodType.paramNames.collectFirst:
                case DerivedName(n, _) as name if n == originalName: name
            .map(param => getLocalValue(JavaEncoding.encode(param)))

        open def getStaticObject(obj: ClassSymbol): Tree =
            Apply(
                Select(expressionThis, termName("getStaticObject")),
                List(Literal(Constant(JavaEncoding.encode(obj))))
            )

        open def getField(tree: Tree)(qualifier: Tree, field: TermSymbol): Tree =
            if field.owner.isTerm:
                report.error(s"Cannot access local val {field.name} in {field.owner} as field", tree.srcPos)
                ref(defn.Predef_undefined)
            else:
                Apply(
                    Select(expressionThis, termName("getField")),
                    List(qualifier, Literal(Constant(JavaEncoding.encode(field.owner.asType))), Literal(Constant(JavaEncoding.encode(field.name))))
                )

        open def setField(tree: Tree)(qualifier: Tree, field: TermSymbol, value: Tree): Tree =
            if field.owner.isTerm:
                report.error(s"Cannot access local var {field.name} in {field.owner} as field", tree.srcPos)
                ref(defn.Predef_undefined)
            else:
                Apply(
                    Select(expressionThis, termName("setField")),
                    List(qualifier, Literal(Constant(JavaEncoding.encode(field.owner.asType))), Literal(Constant(JavaEncoding.encode(field.name))), value)
                )

        open def evaluateByName(function: Tree): Tree =
            castFunction = function.cast(defn.Function0.typeRef.appliedTo(defn.AnyType))
            Apply(Select(castFunction, termName("apply")), List())

        open def callMethod(tree: Tree)(qualifier: Tree, method: TermSymbol, args: List[Tree]): Tree =
            methodType = method.info.asInstanceOf[MethodType]
            paramTypesNames = methodType.paramInfos.map(JavaEncoding.encode)

            paramTypesArray =
                JavaSeqLiteral(paramTypesNames.map(t => Literal(Constant(t))), TypeTree(ctx.definitions.StringType))

            def unknownCapture(name: Name): Tree =
                report.error(s"Unknown captured variable {name} in {method}", reflectEval.srcPos)
                ref(defn.Predef_undefined)

            capturedArgs =
                methodType.paramNames.dropRight(args.size).map:
                    case DerivedName(underlying, _) as name:
                        capturedValue(tree)(method, underlying).getOrElse(unknownCapture(name))
                    case name: unknownCapture(name)

            erasedMethodInfo = atPhase(Phases.elimErasedValueTypePhase)(method.info).asInstanceOf[MethodType]

            unboxedArgs =
                erasedMethodInfo.paramInfos.takeRight(args.size).zip(args).map:
                    case (tpe: ErasedValueType, arg): unboxValueClass(arg, tpe)
                    case (_, arg): arg

            returnTypeName = JavaEncoding.encode(methodType.resType)
            methodName = JavaEncoding.encode(method.name)

            result =
                Apply(
                    Select(expressionThis, termName("callMethod")),
                    List(qualifier, Literal(Constant(JavaEncoding.encode(method.owner.asType))), Literal(Constant(methodName)), paramTypesArray, Literal(Constant(returnTypeName)), JavaSeqLiteral(capturedArgs ++ unboxedArgs, TypeTree(ctx.definitions.ObjectType)))
                )

            match erasedMethodInfo.resType:
            case (tpe: ErasedValueType): boxValueClass(tpe.tycon.typeSymbol.asClass, result)
            case _: result
        end callMethod

        open def callConstructor(tree: Tree)(qualifier: Tree, ctor: TermSymbol, args: List[Tree]): Tree =
            methodType = ctor.info.asInstanceOf[MethodType]
            paramTypesNames = methodType.paramInfos.map(JavaEncoding.encode)
            clsName = JavaEncoding.encode(methodType.resType)

            capturedArgs =
                methodType.paramNames.dropRight(args.size).map:
                    case outer if outer == nme.OUTER: qualifier
                    case DerivedName(underlying, _) as name:
                        # if derived then probably a capture
                        capturedValue(tree: Tree)(ctor.owner, underlying).getOrElse:
                            report.error(s"Unknown captured variable {name} in {ctor} of {ctor.owner}", reflectEval.srcPos)
                            ref(defn.Predef_undefined)
                    case name:
                        paramName = JavaEncoding.encode(name)
                        getLocalValue(paramName)

            erasedCtrInfo = atPhase(Phases.elimErasedValueTypePhase)(ctor.info).asInstanceOf[MethodType]

            unboxedArgs =
                erasedCtrInfo.paramInfos.takeRight(args.size).zip(args).map:
                    case (tpe: ErasedValueType, arg): unboxValueClass(arg, tpe)
                    case (_, arg): arg

            paramTypesArray =
                JavaSeqLiteral(paramTypesNames.map(t => Literal(Constant(t))), TypeTree(ctx.definitions.StringType))

            Apply(
                Select(expressionThis, termName("callConstructor")),
                List(Literal(Constant(clsName)), paramTypesArray, JavaSeqLiteral(capturedArgs ++ unboxedArgs, TypeTree(ctx.definitions.ObjectType)))
            )
        end callConstructor

        private def capturedValue(tree: Tree)(sym: Symbol, originalName: TermName): Option[Tree] =
            encodedName = JavaEncoding.encode(originalName)
            if expressionStore.classOwners.contains(sym): capturedByClass(tree: Tree)(sym.asClass, originalName)
            else if config.localVariables.contains(encodedName): Some(getLocalValue(encodedName))
            else:
                # if the captured value is not a local variables
                # then it must have been captured by the outer method
                expressionStore.capturingMethod.flatMap(getMethodCapture(_, originalName))

        private def capturedByClass(tree: Tree)(cls: ClassSymbol, originalName: TermName): Option[Tree] =
            target = expressionStore.classOwners.indexOf(cls)

            qualifier =
                expressionStore.classOwners.drop(1).take(target).foldLeft(getThisObject): (q, cls) =>
                    getOuter(q, cls)

            getClassCapture(tree: Tree)(qualifier, originalName, cls)

private object ResolveReflectEval:
    val name = "resolvReflectEval"
