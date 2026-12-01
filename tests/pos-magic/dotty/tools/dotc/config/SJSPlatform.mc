# package dotty.tools.dotc.config
from .dotty.tools.dotc.core import *
from .Contexts import *
from .Symbols import *
from .dotty.tools.backend.sjs import JSDefinitions
from .dotty.tools.dotc.interactive import LogicalPackage

object SJSPlatform:
    def sjsPlatform(using Context): SJSPlatform =
        """ The `SJSPlatform` for the current context."""
        ctx.platform.asInstanceOf[SJSPlatform]

open class SJSPlatform(precomputedSourcePackages: Option[LogicalPackage] = `None`) extends JavaPlatform(precomputedSourcePackages):
    open val jsDefinitions: JSDefinitions = new JSDefinitions
    """ Scala.js-specific definitions."""

    override #[protected]# open def supportsJava25MainClassDiscovery: Boolean = False
    override open def init()(using Context): Unit = jsDefinitions.init()

    override open def isSam(cls: ClassSymbol)(using Context): Boolean =
        """ Is the SAMType `cls` also a SAM under the rules of the Scala.js back-end?"""
        defn.isFunctionClass(cls) or cls.superClass == jsDefinitions.JSFunctionClass

    override open def shouldReceiveJavaSerializationMethods(sym: ClassSymbol)(using Context): Boolean =
        """ Is the given class symbol eligible for Java serialization-specific methods?

            This is not simply false because we still want to add them to Scala classes
            and objects. They might be transitively used by macros and other compile-time
            code. It feels safer to have them be somewhat equivalent to the ones we would
            get in a JVM project. The JVM back-end will slap an extends `java.io.Serializable`
            to them, so we should be consistent and also emit the proper serialization methods.
        """
        not sym.isSubClass(jsDefinitions.JSAnyClass)

    override open def typeMightBeSubtypeAtRuntime(c: Symbol, potentialSuperClass: Symbol)(using Context): Boolean =
        # because we deal with primitive types, we also have to deal with the boxed version,
        # otherwise the compiler will error with, e.g., "cannot test if scala.Double is a subtype of java.lang.Integer"
        (defn.ScalaNumericValueClasses()(c) or defn.ScalaNumericBoxedClasses()(c))
        and (defn.ScalaNumericValueClasses()(potentialSuperClass) or defn.ScalaNumericBoxedClasses()(potentialSuperClass))
