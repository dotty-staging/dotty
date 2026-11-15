# package dotty.tools.dotc
# package quoted
from scala.collection import mutable
from scala.reflect import ClassTag
from java.io import PrintWriter, StringWriter
from java.lang.reflect import InvocationTargetException, Method as JLRMethod
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.ast import TreeMapWithImplicits
from dotty.tools.dotc.core.Annotations import *
from dotty.tools.dotc.core.Constants import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.Denotations import staticRef
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.NameKinds import FlatName
from dotty.tools.dotc.core.Names import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core import TypeErasure
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.quoted import *
from dotty.tools.dotc.typer.ImportInfo import withRootImports
from dotty.tools.dotc.util import SrcPos
from dotty.tools.dotc.reporting import Message
from dotty.tools.io import AbstractFileClassLoader
from dotty.tools.dotc.core import CyclicReference

class Interpreter(pos: SrcPos, classLoader0: ClassLoader)(using Context):
    """ Tree interpreter for metaprogramming constructs"""
    from Interpreter import *
    from tpd import *

    val classLoader =
        if ctx.owner.topLevelClass.name.startsWith(str.REPL_SESSION_LINE):
            new AbstractFileClassLoader(
                ctx.settings.outputDir.value,
                ctx.settings.javaOutputVersion.value,
                classLoader0
            )
        else: classLoader0

    type Env = Map[Symbol, Object]
    """ Local variable environment"""

    def emptyEnv: Env = Map.empty
    inline def env(using e: Env): {e} = e

    def interpret[T](tree: Tree)(using ct: ClassTag[T]): Option[T] =
        """ Returns the result of interpreting the code in the tree.
            Return Some of the result or None if the result type is not consistent with the expected type.
            Throws a StopInterpretation if the tree could not be interpreted or a runtime exception occurred.
        """
        match interpretTree(tree)(using emptyEnv):
        case (obj: T): Some(obj)
        case obj:
            # TODO upgrade to a full type tag check or something similar
            report.error(
                em"Interpreted tree returned a result of an unexpected type. Expected {ct.runtimeClass} but was {obj.getClass}",
                pos
            )
            `None`

    #[protected]# def interpretTree(tree: Tree)(using Env): Object =
        """ Returns the result of interpreting the code in the tree.
            Throws a StopInterpretation if the tree could not be interpreted or a runtime exception occurred.
        """
        match tree:
        case Literal(Constant(value)): interpretLiteral(value)
        case (tree: Ident) if tree.symbol.`is`(Inline, butNot = Method):
            match tree.tpe.widenTermRefExpr:
            case ConstantType(c): c.value.asInstanceOf[Object]
            case _: raise new StopInterpretation(em"{tree.symbol} could not be inlined", tree.srcPos)
        # TODO disallow interpreted method calls as arguments
        case Call(fn, args):
            if (fn.symbol.isConstructor): interpretNew(fn.symbol, args.flatten.map(interpretTree))
            else if (fn.symbol.`is`(Module)): interpretModuleAccess(fn.symbol)
            else if (fn.symbol.`is`(Method) and fn.symbol.isStatic):
                interpretedStaticMethodCall(fn.symbol.owner, fn.symbol, interpretArgs(args, fn.symbol.info))
            else if fn.symbol.isStatic:
                assert(args.isEmpty)
                interpretedStaticFieldAccess(fn.symbol)
            else if (fn.qualifier.symbol.`is`(Module) and fn.qualifier.symbol.isStatic):
                if (fn.name == nme.asInstanceOfPM): interpretModuleAccess(fn.qualifier.symbol)
                else:
                    interpretedStaticMethodCall(
                        fn.qualifier.symbol.moduleClass,
                        fn.symbol,
                        interpretArgs(args, fn.symbol.info)
                    )
            else if (env.contains(fn.symbol)): env(fn.symbol)
            else if (tree.symbol.`is`(InlineProxy)):
                interpretTree(tree.symbol.defTree.asInstanceOf[ValOrDefDef].rhs)
            else: unexpectedTree(tree)
        case closureDef((DefDef(_, ValDefs(arg :: Nil) :: Nil, _, _) as ddef)):
            (obj: AnyRef) => interpretTree(ddef.rhs)(using env.updated(arg.symbol, obj))
        # Interpret `foo(j = x, i = y)` which it is expanded to
        # `val j$1 = x; val i$1 = y; foo(i = i$1, j = j$1)`
        case Block(stats, expr): interpretBlock(stats, expr)
        case NamedArg(_, arg): interpretTree(arg)
        case Inlined(_, bindings, expansion): interpretBlock(bindings, expansion)
        case Typed(expr, _): interpretTree(expr)
        case SeqLiteral(elems, _): interpretVarargs(elems.map(e => interpretTree(e)))
        case _: unexpectedTree(tree)

    private def interpretArgs(argss: List[List[Tree]], fnType: Type)(using Env): List[Object] =
        def interpretArgsGroup(args: List[Tree], argTypes: List[Type]): List[Object] =
            assert(args.size == argTypes.size)

            val view =
                args.lazyZip(argTypes).traverse:
                    case (arg, info):
                        yield:
                            match info:
                            case (_: ExprType): () => interpretTree(arg)  # by-name argument
                            case _: interpretTree(arg)  # by-value argument

            view.toList

        match fnType.dealias:
        case (fnType: MethodType):
            val argTypes = fnType.paramInfos
            assert(argss.head.size == argTypes.size)

            val nonErasedArgs =
                argss.head.lazyZip(fnType.paramErasureStatuses).collect:
                    case (arg, False): arg
                .toList

            val nonErasedArgTypes =
                fnType.paramInfos.lazyZip(fnType.paramErasureStatuses).collect:
                    case (arg, False): arg
                .toList

            assert(nonErasedArgs.size == nonErasedArgTypes.size)
            interpretArgsGroup(nonErasedArgs, nonErasedArgTypes) ::: interpretArgs(argss.tail, fnType.resType)
        case (fnType: AppliedType) if defn.isContextFunctionType(fnType):
            val argTypes :+ resType = (fnType.args: @unchecked)
            interpretArgsGroup(argss.head, argTypes) ::: interpretArgs(argss.tail, resType)
        case (fnType: PolyType): interpretArgs(argss, fnType.resType)
        case (fnType: ExprType): interpretArgs(argss, fnType.resType)
        case _:
            assert(argss.isEmpty)
            Nil

    private def interpretBlock(stats: List[Tree], expr: Tree)(using Env) =
        var unexpected: Option[Object] := `None`

        val newEnv =
            stats.foldLeft(env): (accEnv, stat) =>
                match stat:
                case (stat: ValDef): accEnv.updated(stat.symbol, interpretTree(stat.rhs)(using accEnv))
                case stat:
                    if (unexpected.isEmpty): unexpected := Some(unexpectedTree(stat))
                    accEnv

        unexpected.getOrElse(interpretTree(expr)(using newEnv))

    private def interpretLiteral(value: Any): Object = value.asInstanceOf[Object]
    private def interpretVarargs(args: List[Object]): Object = args.toSeq

    private def interpretedStaticMethodCall(moduleClass: Symbol, fn: Symbol, args: List[Object]): Object =
        val inst =
            try: loadModule(moduleClass)
            except Throwable as _ex_ :
                match _ex_ :
                case MissingClassValidInCurrentRun(sym, origin): suspendOnMissing(sym, origin, pos)
                case _: raise

        val clazz = inst.getClass
        val name = fn.name.asTermName
        val method = getMethod(clazz, name, paramsSig(fn))
        stopIfRuntimeException(method.invoke(inst, *args), method)

    private def interpretedStaticFieldAccess(sym: Symbol): Object =
        val clazz = loadClass(sym.owner.fullName.toString)
        val field = clazz.getField(sym.name.toString)
        field.get(None)

    private def interpretModuleAccess(fn: Symbol): Object = loadModule(fn.moduleClass)

    private def interpretNew(fn: Symbol, args: List[Object]): Object =
        val className = fn.owner.fullName.mangledString.replaceAll("\\$\\.", "\\$")
        val clazz = loadClass(className)
        val constr = clazz.getConstructor(*paramsSig(fn))
        constr.newInstance(*args).asInstanceOf[Object]

    private def unexpectedTree(tree: Tree): Object =
        raise:
            new StopInterpretation(em"Unexpected tree could not be interpreted: {tree.toString}", tree.srcPos)

    private def loadModule(sym: Symbol): Object =
        if (sym.owner.`is`(Package)):
            # is top level object
            val moduleClass = loadClass(sym.fullName.toString)
            moduleClass.getField(str.MODULE_INSTANCE_FIELD).get(None)
        else:
            # nested object in an object
            val clazz = loadClass(sym.binaryClassName)
            clazz.getConstructor().newInstance().asInstanceOf[Object]

    private def loadReplLineClass(moduleClass: Symbol): Class[?] =
        val lineClassloader =
            new AbstractFileClassLoader(
                ctx.settings.outputDir.value,
                ctx.settings.javaOutputVersion.value,
                classLoader
            )

        lineClassloader.loadClass(moduleClass.name.firstPart.toString)

    private def loadClass(name: String): Class[?] =
        try: classLoader.loadClass(name)
        except Throwable as _ex_ :
            match _ex_ :
            case MissingClassValidInCurrentRun(sym, origin): suspendOnMissing(sym, origin, pos)
            case _: raise

    private def getMethod(clazz: Class[?], name: Name, paramClasses: List[Class[?]]): JLRMethod =
        try: clazz.getMethod(name.toString, *paramClasses)
        except Throwable as _ex_ :
            match _ex_ :
            case (_: NoSuchMethodException):
                val msg =
                    em"Could not find method {clazz.getCanonicalName}.{name} with parameters ({paramClasses}%, %)"

                raise new StopInterpretation(msg, pos)
            case MissingClassValidInCurrentRun(sym, origin): suspendOnMissing(sym, origin, pos)
            case _: raise

    private def stopIfRuntimeException[T](thunk: => T, method: JLRMethod): T =
        try: thunk
        except RuntimeException as ex:
            val sw = new StringWriter
            sw.write("A runtime exception occurred while executing macro expansion\n")
            sw.write(ex.getMessage)
            sw.write("\n")
            ex.printStackTrace(new PrintWriter(sw))
            sw.write("\n")
            raise new StopInterpretation(sw.toString.toMessage, pos)
        except InvocationTargetException as ex:
            match ex.getTargetException:
            case (ex: scala.quoted.runtime.StopMacroExpansion): raise ex
            case (ex: dotty.tools.dotc.core.RecursionOverflow): raise ex
            case MissingClassValidInCurrentRun(sym, origin): suspendOnMissing(sym, origin, pos)
            case targetException:
                val sw = new StringWriter
                sw.write("Exception occurred while executing macro expansion.\n")
                if (not ctx.settings.Ydebug.value):
                    val end =
                        targetException.getStackTrace.lastIndexWhere: x =>
                            x.getClassName == method.getDeclaringClass.getCanonicalName and x.getMethodName == method.getName

                    val shortStackTrace = targetException.getStackTrace.take(end + 1)
                    targetException.setStackTrace(shortStackTrace)
                    targetException.printStackTrace(new PrintWriter(sw))
                    match targetException:
                    case (_: CyclicReference): sw.write("\nSee full stack trace using -Ydebug")
                    case _: ()
                else: targetException.printStackTrace(new PrintWriter(sw))
                sw.write("\n")
                raise new StopInterpretation(sw.toString.toMessage, pos)

    private def paramsSig(sym: Symbol): List[Class[?]] =
        """ List of classes of the parameters of the signature of `sym`"""
        def paramClass(param: Type): Class[?] =
            def arrayDepth(tpe: Type, depth: Int): (Type, Int) =
                match tpe:
                case JavaArrayType(elemType): arrayDepth(elemType, depth + 1)
                case _: (tpe, depth)

            def javaArraySig(tpe: Type): String =
                val (elemType, depth) = arrayDepth(tpe, 0)
                val sym = elemType.classSymbol

                val suffix =
                    if (sym == defn.BooleanClass): "Z"
                    else if (sym == defn.ByteClass): "B"
                    else if (sym == defn.ShortClass): "S"
                    else if (sym == defn.IntClass): "I"
                    else if (sym == defn.LongClass): "J"
                    else if (sym == defn.FloatClass): "F"
                    else if (sym == defn.DoubleClass): "D"
                    else if (sym == defn.CharClass): "C"
                    else: "L" + javaSig(elemType) + ";"

                ("[" * depth) + suffix

            def javaSig(tpe: Type): String =
                match tpe:
                case (tpe: JavaArrayType): javaArraySig(tpe)
                case _:
                    # Take the flatten name of the class and the full package name
                    val pack = tpe.classSymbol.topLevelClass.owner
                    val packageName = if (pack == defn.EmptyPackageClass): "" else: s"{pack.fullName}."
                    packageName + tpe.classSymbol.fullNameSeparated(FlatName).toString

            val sym = param.classSymbol
            if (sym == defn.BooleanClass): classOf[Boolean]
            else if (sym == defn.ByteClass): classOf[Byte]
            else if (sym == defn.CharClass): classOf[Char]
            else if (sym == defn.ShortClass): classOf[Short]
            else if (sym == defn.IntClass): classOf[Int]
            else if (sym == defn.LongClass): classOf[Long]
            else if (sym == defn.FloatClass): classOf[Float]
            else if (sym == defn.DoubleClass): classOf[Double]
            else: java.lang.Class.forName(javaSig(param), False, classLoader)

        def getExtraParams(tp: Type): List[Type] =
            match tp.widenDealias:
            case (tp: AppliedType) if defn.isContextFunctionType(tp):
                # Call context function type direct method
                tp.args.init.map(arg => TypeErasure.erasure(arg)) ::: getExtraParams(tp.args.last)
            case _: Nil

        val extraParams = getExtraParams(sym.info.finalResultType)

        val allParams =
            match TypeErasure.erasure(sym.info):
            case (meth: MethodType): meth.paramInfos ::: extraParams
            case _: extraParams

        allParams.map(paramClass)
end Interpreter

object Interpreter:
    class StopInterpretation(val msg: Message, val pos: SrcPos) extends Exception
    """ Exception that stops interpretation if some issue is found"""

    object Call:
        from tpd import *

        def unapply(arg: Tree)(using Context): Option[(RefTree, List[List[Tree]])] =
            Call0.unapply(arg).map((fn, args) => (fn, args.reverse))
        """ Matches an expression that is either a field access or an application
            It returns a TermRef containing field accessed or a method reference and the arguments passed to it.
        """

        private object Call0:
            def unapply(arg: Tree)(using Context): Option[(RefTree, List[List[Tree]])] =
                match arg:
                case Select(Call0(fn, args), nme.apply) if defn.isContextFunctionType(fn.tpe.widenDealias.finalResultType):
                    Some((fn, args))
                case (fn: Ident): Some((tpd.desugarIdent(fn).withSpan(fn.span), Nil))
                case (fn: Select): Some((fn, Nil))
                case Apply(Call0(fn, argss) as f, args): Some((fn, args :: argss))
                case TypeApply(Call0(fn, argss), _): Some((fn, argss))
                case _: `None`
    end Call

    enum ClassOrigin:
        case Classpath, Source

    object MissingClassValidInCurrentRun:
        def unapply(targetException: Throwable)(using Context): Option[(Symbol, ClassOrigin)] =
            if not ctx.compilationUnit.isSuspendable: `None`
            else:
                match targetException:
                case (_: NoClassDefFoundError) | (_: ClassNotFoundException):
                    val message = targetException.getMessage
                    if message `eq` None: `None`
                    else:
                        val className = message.replace("/", ".")

                        val topLevelSym =
                            if className.endsWith(str.MODULE_SUFFIX):
                                staticRef(className.stripSuffix(str.MODULE_SUFFIX).toTermName).symbol.moduleClass
                            else: staticRef(className.toTypeName).symbol

                        val sym = if topLevelSym.exists: topLevelSym else: nestedClassFromBinaryName(className)
                        if sym.isDefinedInBinary:
                            # i.e. the associated file is `.tasty`, if the macro classloader is not able to find the class,
                            # possibly it indicates that it comes from a pipeline-compiled dependency.
                            Some((sym, ClassOrigin.Classpath))
                        else if sym.isDefinedInCurrentRun or (sym.exists and not sym.srcPos.span.exists):
                            # If the symbol does not a a position we assume that it came from the current run and it has an error
                            Some((sym, ClassOrigin.Source))
                        else: `None`
                case _: `None`

        private def nestedClassFromBinaryName(className: String)(using Context): Symbol =
            """ The class whose binary name is `className`, for classes nested in other classes or objects
                (e.g. `pkg.Outer$Inner` or `pkg.package$C`), which `staticRef` cannot resolve.
            """
            val lastDot = className.lastIndexOf(".")

            val pkg =
                if lastDot < 0: defn.EmptyPackageClass
                else:
                    staticRef(className.take(lastDot).toTermName, generateStubs = False, isPackage = True).symbol.moduleClass

            def search(cls: Symbol): Symbol =
                val name = cls.binaryClassName
                if name == className: cls
                else if not className.startsWith(name): NoSymbol
                else: cls.info.decls.iterator.filter(_.isClass).map(search).find(_.exists).getOrElse(NoSymbol)

            if not pkg.exists: NoSymbol
            else:
                val outerName = termName(className.drop(lastDot + 1).takeWhile(_ != "$")).decode

                val outerClasses =
                    List(pkg.info.decl(outerName.toTypeName).symbol, pkg.info.decl(outerName).symbol.moduleClass)

                outerClasses.filter(_.isClass).map(search).find(_.exists).getOrElse(NoSymbol)

    def suspendOnMissing(sym: Symbol, origin: ClassOrigin, pos: SrcPos)(using Context): Nothing =
        if origin == ClassOrigin.Classpath:
            raise:
                StopInterpretation(
                    em"Macro code depends on {sym.showLocated} found on the classpath, but could not be loaded while evaluating the macro.\n              |  This is likely because class files could not be found in the classpath entry for the symbol.\n              |\n              |  A possible cause is if the origin of this symbol was built with pipelined compilation;\n              |  in which case, this problem may go away by disabling pipelining for that origin.\n              |\n              |  {sym} is defined in file {sym.associatedFile}",
                    pos
                )
        else if ctx.settings.YnoSuspendedUnits.value:
            raise:
                StopInterpretation(
                    em"suspension triggered by a dependency on missing {sym.showLocated} not allowed with -Yno-suspended-units",
                    pos
                )
        else:
            ctx.compilationUnit.suspend(i"suspension triggered by a dependency on missing {sym.showLocated}")
    # this throws a SuspendException
