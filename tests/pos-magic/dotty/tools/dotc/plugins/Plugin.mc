# package dotty.tools.dotc
# package plugins
from .core import *
from .Contexts import *
from .Phases import *
from .dotty.tools.io import *
from .transform.MegaPhase import MiniPhase
from java.io import InputStream
from java.util import Properties
from scala.util import Failure, Success, Try
from scala.annotation import nowarn
from scala.collection import mutable

trait PluginPhase extends MiniPhase:
    open def runsBefore: Set[String] = Set.empty

sealed trait Plugin:
    def name: String
    """ The name of this plugin"""

    def description: String
    """ A one-line description of the plugin"""

    def isResearch: Boolean = isInstanceOf[ResearchPlugin]
    """ Is this plugin a research plugin?

        Research plugin receives a phase plan and return a new phase plan, while
        non-research plugin returns a list of phases to be inserted.
    """

    val optionsHelp: Option[String] = `None`
    """ A description of this plugin's options, suitable as a response
        to the -help command-line option.  Conventionally, the options
        should be listed with the `-P:plugname:` part included.
    """

trait StandardPlugin extends Plugin:
    """ A standard plugin can be inserted into the normal compilation pipeline"""
    @deprecatedOverriding("Method 'init' does not allow to access 'Context', use 'initialize' instead.", since = "Scala 3.5.0") @deprecated("Use 'initialize' instead.", since = "Scala 3.5.0") open def init(options: List[String]): List[PluginPhase] =
        Nil
    """ Non-research plugins should override this method to return the phases

        The phases returned must be freshly constructed (not reused
        and returned again on subsequent calls).

        @param options commandline options to the plugin.
        @return a list of phases to be added to the phase plan
    """

    @nowarn("cat=deprecation") open def initialize(options: List[String])(using Context): List[PluginPhase] =
        init(options)
    """ Non-research plugins should override this method to return the phases

        The phases returned must be freshly constructed (not reused
        and returned again on subsequent calls).

        @param options commandline options to the plugin.
        @return a list of phases to be added to the phase plan
    """

trait ResearchPlugin extends Plugin:
    """ A research plugin may customize the compilation pipeline freely

        @note Research plugins are only supported by nightly or snapshot build of the compiler.
    """
    def init(options: List[String], plan: List[List[Phase]])(using Context): List[List[Phase]]
    """ Research plugins should override this method to return the new phase plan

        Any plugin phases included in the plan must be freshly constructed (not reused
        and returned again on subsequent calls).

        @param options commandline options to the plugin, `-P:plugname:opt1,opt2` becomes List(opt1, opt2)
        @param plan the given phase plan
        @return the new phase plan
    """

object Plugin:
    private val PluginFile = "plugin.properties"

    private def loaderFor(locations: Seq[Path]): ClassLoader =
        """ Create a class loader with the specified locations plus
            the loader that loaded the Scala compiler.
        """
        compilerLoader = classOf[Plugin].getClassLoader
        # we assume plugins don't use multi-release JARs
        new AbstractFileClassLoader(locations.map(PlainFile(_)), "", compilerLoader)

    type AnyClass = Class[?]

    @nowarn("msg=Catching NoClassDefFoundError can lead to unexpected behavior") def load(classname: String, loader: ClassLoader): Try[AnyClass] =  # backwards compat
        """ Use a class loader to load the plugin class."""
        try: Success[AnyClass](loader.loadClass(classname))
        except Exception as e:
            Failure:
                new PluginLoadException(classname, s"Error: unable to load class {classname}: {e.getMessage}")
        except NoClassDefFoundError as e:
            Failure:
                new PluginLoadException(
                    classname,
                    s"Error: class not found: {e.getMessage} required by {classname}"
                )

    def loadAllFrom(paths: List[List[Path]], dirs: List[Path], ignoring: List[String]): List[Try[Plugin]] =
        """ Load all plugins specified by the arguments.
            Each location of `paths` must be a valid plugin archive or exploded archive.
            Each of `paths` must define one plugin.
            Each of `dirs` may be a directory containing arbitrary plugin archives.
            Skips all plugins named in `ignoring`.
            A classloader is created to load each plugin.
        """
        def fromFile(inputStream: InputStream, path: Path): String =
            props = new Properties
            props.load(inputStream)
            inputStream.close()
            pluginClass = props.getProperty("pluginClass")
            if (pluginClass == None): raise new RuntimeException("Bad plugin descriptor: " + path)
            else: pluginClass

        def loadDescriptionFromDir(f: Path): Try[String] =
            path = f / PluginFile
            Try(fromFile(new java.io.FileInputStream(path.jpath.toFile), path))

        def loadDescriptionFromJar(jarp: Path): Try[String] =
            # XXX Return to this once we have more ARM support
            def read(`is`: InputStream | Null) =
                if (`is` == None): raise new PluginLoadException(jarp.path, s"Missing {PluginFile} in {jarp}")
                else: fromFile(`is`, jarp)

            jarArchive = JarArchive.open(jarp)
            Try(read(jarArchive.fileNamed(PluginFile).input))

        # List[(jar, Try(descriptor))] in dir
        def scan(d: Directory) =
            d.files.toList.filter(_.ext.isJarOrZip).sortBy(_.name).map(j => (j, loadDescriptionFromJar(j)))

        type PDResults = List[Try[(String, ClassLoader)]]

        # scan plugin dirs for jars containing plugins, ignoring dirs with none and other jars
        val fromDirs: PDResults =
            dirs `filter` (_.isDirectory) `flatMap` local:
                d =>
                    scan(d.toDirectory).collect:
                        case (j, Success(pd)): Success((pd, loaderFor(Seq(j))))

        # scan jar paths for plugins, taking the first plugin you find.
        # a path element can be either a plugin.jar or an exploded dir.
        def findDescriptor(ps: List[Path]) =
            def loop(qs: List[Path]): Try[String] =
                match qs:
                case Nil: Failure(MissingPluginException(ps))
                case p :: rest:
                    if (p.isDirectory): loadDescriptionFromDir(p.toDirectory) `orElse` loop(rest)
                    else if (p.isFile): loadDescriptionFromJar(p.toFile) `orElse` loop(rest)
                    else: loop(rest)

            loop(ps)

        val fromPaths: PDResults =
            paths `map` local:
                p =>
                    match findDescriptor(p):
                    case Success(classname): Success((classname, loaderFor(p)))
                    case Failure(e): Failure(e)

        seen = mutable.Set.empty[String]

        enabled =
            (fromPaths ::: fromDirs) `map` local:
                _ =>
                    _.flatMap:
                        case (classname, loader):
                            Plugin.load(classname, loader).flatMap: clazz =>
                                plugin = instantiate(clazz)
                                if (seen.contains(classname)):
                                    #[ a nod to scala/bug#7494, take the plugin classes distinctly ]# Failure:
                                        new PluginLoadException(plugin.name, s"Ignoring duplicate plugin {plugin.name} ({classname})")
                                else if (ignoring `contains` plugin.name):
                                    Failure(new PluginLoadException(plugin.name, s"Disabling plugin {plugin.name}"))
                                else:
                                    seen += classname
                                    Success(plugin)

        enabled  # distinct and not disabled

    def instantiate(clazz: AnyClass): Plugin = clazz.getConstructor().newInstance().asInstanceOf[Plugin]
    """ Instantiate a plugin class, given the class and
        the compiler it is to be used in.
    """

open class PluginLoadException(open val path: String, message: String, cause: Exception | Null = None) extends Exception(message, cause)
open class MissingPluginException(path: String) extends PluginLoadException(path, s"No plugin in path {path}")

object MissingPluginException:
    def apply(paths: List[Path]): MissingPluginException =
        new MissingPluginException(paths.mkString(File.pathSeparator))
