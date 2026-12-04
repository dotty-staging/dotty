# package dotty.tools
# package dotc
# package config
from .io import *
from .classpath import ClassPath
from .core import *
from .Symbols import *
from .Types import *
from .Contexts import *
from .StdNames import *
from .Flags import *
from .interactive import LogicalPackage
from .transform import ExplicitOuter
from scala.util.Properties import isJavaAtLeast

open class JavaPlatform(precomputedSourcePackages: Option[LogicalPackage] = `None`) extends Platform:
    private var currentClassPath: Option[ClassPath] := `None`

    open def classPath(using Context): ClassPath =
        if (currentClassPath.isEmpty):
            currentClassPath := Some(new PathResolver(precomputedSourcePackages).result)
        cp = currentClassPath.get
        cp

    # The given symbol is a method with the right name and signature to be a runnable java program.
    open def isMainMethod(sym: Symbol)(using Context): Boolean =
        sym.name == nme.main and isMainMethodType(sym.info, allowNoArgs = False)

    private def isMainMethodType(info: Type, allowNoArgs: Boolean)(using Context): Boolean =
        match info:
        case MethodTpe(_, parameters, resultType) if resultType.isRef(defn.UnitClass):
            match parameters:
            case defn.ArrayOf(elementType) :: Nil: elementType =:= defn.StringType
            case Nil: allowNoArgs
            case _: False
        case ExprType(resultType): allowNoArgs and resultType.isRef(defn.UnitClass)
        case _: False

    #[protected]# open def supportsJava25MainClassDiscovery: Boolean = True

    override open def isMainClass(sym: ClassSymbol)(using Context): Boolean =
        if supportsJava25MainClassDiscovery and isJavaAtLeast(25):
            sym.isStatic and not sym.isOneOf(AbstractOrTrait) and hasJava25Main(sym)
        else: super.isMainClass(sym)

    private def hasJava25Main(sym: ClassSymbol)(using Context): Boolean =
        sym.info.member(nme.main).hasAltWith: d =>
            main = d.symbol
            not main.`is`(Private) and isMainMethodType(main.info, allowNoArgs = True)
            and isInvocableJava25Main(sym, main)

    private def isInvocableJava25Main(owner: ClassSymbol, main: Symbol)(using Context): Boolean =
        if isEmittedAsStaticMethod(main): True
        else if owner.`is`(Module): main.isPublic
        else: hasInvocableNoArgConstructor(owner)

    private def isEmittedAsStaticMethod(sym: Symbol)(using Context): Boolean =
        sym.`is`(JavaStatic) or sym.isScalaStatic

    private def hasInvocableNoArgConstructor(sym: ClassSymbol)(using Context): Boolean =
        sym.info.member(nme.CONSTRUCTOR).hasAltWith: d =>
            constructor = d.symbol
            not constructor.`is`(Private) and not constructor.info.takesParams

    open def addToClassPath(cPath: ClassPath)(using Context): Unit =
        currentClassPath := Some(ClassPath.add(classPath, cPath))

    open def updateClassPath(subst: Map[ClassPath, ClassPath]): Unit =
        """ Update classpath with a substituted subentry"""
        currentClassPath := Some(ClassPath.replace(currentClassPath.get, subst))

    open def rootLoader(root: TermSymbol)(using Context): SymbolLoader =
        new SymbolLoaders.PackageLoader(root, classPath)

    # A lambda cannot pass arguments to trait parameters, e.g. empty varargs

    # Superaccessors already show up as abstract methods here, so no test necessary

    # Check if the SAM can be implemented via LambdaMetaFactory
    open def isSam(cls: ClassSymbol)(using Context): Boolean =
        """ Is the SAMType `cls` also a SAM under the rules of the JVM?"""
        cls.isAllOf(NoInitsTrait) and not cls.paramAccessors.exists(_.isTerm) and cls.superClass == defn.ObjectClass and cls.directlyInheritedTraits.forall(_.`is`(NoInits)) and not ExplicitOuter.needsOuterIfReferenced(cls) and cls.typeRef.fields.isEmpty
        and TypeErasure.samExpansionNotNeeded(cls)

    open def isMaybeBoxed(sym: ClassSymbol)(using Context): Boolean =
        """ We could get away with excluding BoxedBooleanClass for the
            purpose of equality testing since it need not compare equal
            to anything but other booleans, but it should be present in
            case this is put to other uses.
        """
        d = defn
        from .d import *
        sym == ObjectClass or sym == JavaSerializableClass or sym == ComparableClass or sym.derivesFrom(BoxedNumberClass) or sym.derivesFrom(BoxedCharClass)
        or sym.derivesFrom(BoxedBooleanClass)

    open def shouldReceiveJavaSerializationMethods(sym: ClassSymbol)(using Context): Boolean = True
    open def newClassLoader(bin: AbstractFile)(using Context): SymbolLoader = new ClassfileLoader(bin)
    open def newTastyLoader(bin: AbstractFile)(using Context): SymbolLoader = new TastyLoader(bin)

    open def typeMightBeSubtypeAtRuntime(c: Symbol, potentialSuperClass: Symbol)(using Context): Boolean =
        # On the JVM, we add an implementation of Serializable to everything
        potentialSuperClass == defn.JavaSerializableClass
