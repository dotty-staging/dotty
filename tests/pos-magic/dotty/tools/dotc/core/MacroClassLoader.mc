# package dotty.tools.dotc.core
from .dotty.tools.io import AbstractFile, AbstractFileClassLoader
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core import Mode
from .dotty.tools.dotc.util import Property
from .dotty.tools.dotc.reporting import trace
from .dotty.tools.dotc.classpath import ClassPath

object MacroClassLoader:
    private val MacroClassLoaderKey = new Property.Key[ClassLoader]
    """ A key to be used in a context property that caches the class loader used for macro expansion"""

    def fromContext(using Context): ClassLoader =
        """ Get the macro class loader"""
        if ctx.mode.`is`(Mode.Interactive):
            # In interactive mode (:dep/:jar), classpath can change during the session.
            # Recompute on demand from the current platform classpath.
            makeMacroClassLoader
        else: ctx.property(MacroClassLoaderKey).getOrElse(makeMacroClassLoader)

    def init(ctx: FreshContext): {ctx} =
        """ Context with a cached macro class loader that can be accessed with `macroClassLoader`"""
        ctx.setProperty(MacroClassLoaderKey, makeMacroClassLoader(using ctx))

    private def makeMacroClassLoader(using Context): ClassLoader =
        trace("new macro class loader"):
            val dirs: List[AbstractFile] =
                def settingsUrls: List[AbstractFile] =
                    entries = ClassPath.expandPath(ctx.settings.classpath.value, expandStar = True)
                    entries.map(cp => dotty.tools.io.PlainFile(dotty.tools.io.Path(cp)))  # may not exist, that's OK

                if ctx.mode.`is`(Mode.Interactive):
                    try: ctx.platform.classPath.searchLocations.toList
                    except IllegalStateException: settingsUrls
                else: settingsUrls

            out = ctx.settings.outputDir.value  # to find classes in case of suspended compilation
            new AbstractFileClassLoader(
                dirs ++ Seq(out),
                ctx.settings.javaOutputVersion.value,
                getClass.getClassLoader
            )
