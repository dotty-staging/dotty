# package dotty.tools.dotc
# package transform
from .core import *
from .dotty.tools.dotc.transform.MegaPhase import *
from .Flags import *
from .Contexts import *
from .Symbols import *
from .Decorators import *

open class CheckReentrant extends MiniPhase:
    """ A no-op transform that checks whether the compiled sources are re-entrant.
        If -Ycheck:reentrant is set, the phase makes sure that there are no variables
        that are accessible from a global object. It excludes from checking paths that
        are labeled with one of the annotations

            @sharable   Indicating a class or val can be safely shared
            @unshared   Indicating an object will not be accessed from multiple threads

        Currently the analysis is only intended to check the dotty compiler itself. To make
        it generally useful we'd need to add at least the following:

         - Handle polymorphic instantiation: We might instantiate a generic class
           with a type that contains vars. If the class contains fields of the generic
           type, this may constitute a path to a shared var, which currently goes undetected.
         - Handle arrays: Array elements are currently ignored because they are often used
           in an immutable way anyway. To do better, it would be helpful to have a type
           for immutable array.
    """
    from .ast.tpd import *
    override open def phaseName: String = CheckReentrant.name
    override open def description: String = CheckReentrant.description
    private var shared: Set[Symbol] := Set.empty
    private var seen: Set[ClassSymbol] := Set.empty
    private var indent: Int := 0
    private val sharableAnnot = new CtxLazy(requiredClass("scala.annotation.internal.sharable"))
    private val unsharedAnnot = new CtxLazy(requiredClass("scala.annotation.internal.unshared"))
    private val scalaJSIRPackageClass = new CtxLazy(getPackageClassIfDefined("dotty.tools.sjs.ir"))

    open def isIgnored(sym: Symbol)(using Context): Boolean =
        sym.hasAnnotation(sharableAnnot()) or sym.hasAnnotation(unsharedAnnot())
        or sym.topLevelClass.owner == scalaJSIRPackageClass()

    # We would add @sharable annotations on ScalaJSVersions and
    # VersionChecks but we do not have control over that code

    open def scanning(sym: Symbol)(op: => Unit)(using Context): Unit =
        report.log(i"{"  " * indent}scanning {sym}")
        indent += 1
        try: op
        finally: indent -= 1

    open def addVars(cls: ClassSymbol)(using Context): Unit =
        if (not seen.contains(cls) and not isIgnored(cls)):
            seen += cls
            scanning(cls):
                for sym in cls.classInfo.decls:
                    if (sym.isTerm and not sym.isSetter and not isIgnored(sym)):
                        if (sym.isMutableVarOrAccessor):
                            report.error:
                                em"possible data race involving globally reachable {sym.showLocated}: {sym.info}\n                    |  use -Ylog:checkReentrant+ to find out more about why the variable is reachable."
                            shared += sym
                        else if (not sym.`is`(Method) or sym.isOneOf(Accessor | ParamAccessor)):
                            scanning(sym)(sym.info.widenExpr.classSymbols.foreach(addVars))
                for parent in cls.parentSyms: addVars(parent.asClass)

    override open def transformTemplate(tree: Template)(using Context): Tree =
        if (ctx.settings.YcheckReentrant.value and tree.symbol.owner.isStaticOwner):
            addVars(tree.symbol.owner.asClass)
        tree

object CheckReentrant:
    val name: String = "checkReentrant"
    val description: String = "check no data races involving global vars"
