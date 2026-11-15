# package dotty.tools
# package dotc
# package config
from WrappedProperties import AccessControl
from io import Directory
from classpath import ClassPath, ClassPathFactory
from PartialFunction import condOpt
from core.Contexts import *
from Settings import *
from dotty.tools.io import File
from dotty.tools.dotc.interactive import LogicalPackage

object PathResolver:
    # Imports property/environment functions which suppress
    # security exceptions.
    from AccessControl import *

    def ppcp(s: String): String =
        """ pretty print class path"""
        match ClassPath.split(s):
        case Nil: ""
        case Seq(x): x
        case xs: xs.map("\n" + _).mkString

    private object Environment:
        """ Values found solely by inspecting environment or property variables."""
        private def searchForBootClasspath =
            from scala.jdk.CollectionConverters import *
            val props = System.getProperties
            # This formulation should be immune to ConcurrentModificationExceptions when system properties
            # we're unlucky enough to witness a partially published result of System.setProperty or direct
            # mutation of the System property map. stringPropertyNames internally uses the Enumeration interface,
            # rather than Iterator, and this disables the fail-fast ConcurrentModificationException.
            val propNames = props.stringPropertyNames()
            propNames.asScala.collectFirst:
                case k if k.endsWith(".boot.class.path"): props.getProperty(k)
            `getOrElse` ""

        def classPathEnv: String = envOrElse("CLASSPATH", "")
        """ Environment variables which java pays attention to so it
            seems we do as well.
        """

        def sourcePathEnv: String = envOrElse("SOURCEPATH", "")
        def javaBootClassPath: String = propOrElse("sun.boot.class.path", searchForBootClasspath)
        def javaExtDirs: String = propOrEmpty("java.ext.dirs")
        def scalaHome: String = propOrEmpty("scala.home")
        def scalaExtDirs: String = propOrEmpty("scala.ext.dirs")

        def javaUserClassPath: String = propOrElse("java.class.path", "")
        """ The java classpath and whether to use it."""

        def useJavaClassPath: Boolean = propOrFalse("scala.usejavacp")

        override def toString: String =
            s"\n      |object Environment {{\n      |  scalaHome          = {scalaHome} (useJavaClassPath = {useJavaClassPath})\n      |  javaBootClassPath  = <{javaBootClassPath.length} chars>\n      |  javaExtDirs        = {ppcp(javaExtDirs)}\n      |  javaUserClassPath  = {ppcp(javaUserClassPath)}\n      |  scalaExtDirs       = {ppcp(scalaExtDirs)}\n      |}}".trim.stripMargin

    object Defaults:
        """ Default values based on those in Environment as interpreted according
            to the path resolution specification.
        """
        def scalaSourcePath: String = Environment.sourcePathEnv
        def javaBootClassPath: String = Environment.javaBootClassPath
        def javaUserClassPath: String = Environment.javaUserClassPath
        def javaExtDirs: String = Environment.javaExtDirs
        def useJavaClassPath: Boolean = Environment.useJavaClassPath
        def scalaHome: String = Environment.scalaHome
        def scalaHomeDir: Directory = Directory(scalaHome)
        def scalaHomeExists: Boolean = scalaHomeDir.isDirectory
        def scalaLibDir: Directory = (scalaHomeDir / "lib").toDirectory
        def scalaClassesDir: Directory = (scalaHomeDir / "classes").toDirectory
        def scalaLibAsJar: File = (scalaLibDir / "scala-library.jar").toFile
        def scalaLibAsDir: Directory = (scalaClassesDir / "library").toDirectory

        def scalaLibDirFound: Option[Directory] =
            if (scalaLibAsJar.isFile): Some(scalaLibDir)
            else if (scalaLibAsDir.isDirectory): Some(scalaClassesDir)
            else: `None`

        def scalaLibFound: String =
            if (scalaLibAsJar.isFile): scalaLibAsJar.path
            else if (scalaLibAsDir.isDirectory): scalaLibAsDir.path
            else: ""

        # XXX It must be time for someone to figure out what all these things
        # are intended to do.  This is disabled here because it was causing all
        # the scala jars to end up on the classpath twice: one on the boot
        # classpath as set up by the runner (or regular classpath under -nobootcp)
        # and then again here.
        def scalaBootClassPath: String = ""
        # scalaLibDirFound match {
        #   case Some(dir) if scalaHomeExists =>
        #     val paths = ClassPath expandDir dir.path
        #     join(paths*)
        #   case _                            => ""
        # }

        def scalaExtDirs: String = Environment.scalaExtDirs
        def scalaPluginPath: String = (scalaHomeDir / "misc" / "scala-devel" / "plugins").path

        override def toString: String =
            "\n      |object Defaults {\n      |  scalaHome            = %s\n      |  javaBootClassPath    = %s\n      |  scalaLibDirFound     = %s\n      |  scalaLibFound        = %s\n      |  scalaBootClassPath   = %s\n      |  scalaPluginPath      = %s\n      |}".trim.stripMargin.format(
                scalaHome,
                ppcp(javaBootClassPath),
                scalaLibDirFound,
                scalaLibFound,
                ppcp(scalaBootClassPath),
                ppcp(scalaPluginPath)
            )

    def main(args: Array[String]): Unit =
        """ Show values in Environment and Defaults when no argument is provided.
            Otherwise, show values in Calculated as if those options had been given
            to a scala runner.
        """
        if (args.isEmpty):
            println(Environment)
            println(Defaults)
        else:
            inContext(ContextBase().initialCtx):
                val ArgsSummary(sstate, rest, errors, warnings) =
                    ctx.settings.processArguments(args.toList, processAll = True, ctx.settingsState)
                errors.foreach(println)
                val pr = inContext(ctx.fresh.setSettings(sstate))(new PathResolver)
                println(" COMMAND: 'scala %s'".format(args.mkString(" ")))
                println("RESIDUAL: 'scala %s'\n".format(rest.mkString(" ")))
                println(pr.result)

from PathResolver import Defaults, ppcp

class PathResolver(precomputedSourcePackages: Option[LogicalPackage] = `None`)(using c: Context):
    from c.base import settings

    private def cmdLineOrElse(name: String, alt: String) =
        match commandLineFor(name):
        case Some("") | `None`: alt
        case Some(x): x

    private def commandLineFor(s: String): Option[String] =
        condOpt(s):
            case "javabootclasspath": settings.javabootclasspath.value
            case "javaextdirs": settings.javaextdirs.value
            case "bootclasspath": settings.bootclasspath.value
            case "extdirs": settings.extdirs.value
            case "classpath" | "cp": settings.classpath.value
            case "sourcepath": settings.sourcepath.value

    object Calculated:
        """ Calculated values based on any given command line options, falling back on
            those in Defaults.
        """
        def scalaHome: String = Defaults.scalaHome
        def useJavaClassPath: Boolean = settings.Yusejavacp.value or Defaults.useJavaClassPath
        def javaBootClassPath: String = cmdLineOrElse("javabootclasspath", Defaults.javaBootClassPath)
        def javaExtDirs: String = cmdLineOrElse("javaextdirs", Defaults.javaExtDirs)
        def javaUserClassPath: String = if (useJavaClassPath): Defaults.javaUserClassPath else: ""
        def scalaBootClassPath: String = cmdLineOrElse("bootclasspath", Defaults.scalaBootClassPath)
        def scalaExtDirs: String = cmdLineOrElse("extdirs", Defaults.scalaExtDirs)

        def sourcePath: String = cmdLineOrElse("sourcepath", Defaults.scalaSourcePath)
        """ Scaladoc doesn't need any bootstrapping, otherwise will create errors such as:
           [scaladoc] ../scala-trunk/src/reflect/scala/reflect/macros/Reifiers.scala:89: error: object api is not a member of package reflect
           [scaladoc] case class ReificationException(val pos: reflect.api.PositionApi, val msg: String) extends Throwable(msg)
           [scaladoc]                                              ^
           Because bootstrapping looks at the sourcepath and creates the package "reflect" in "<root>" it will cause the
           typedIdentifier to pick <root>.reflect instead of the <root>.scala.reflect package.  Thus, no bootstrapping for scaladoc!
        """

        def userClassPath: String =
            if (not settings.classpath.isDefault): settings.classpath.value
            else: sys.env.getOrElse("CLASSPATH", ".")

        # Assemble the elements!
        def basis: List[Iterable[ClassPath]] =
            val release = Option(ctx.settings.javaOutputVersion.value).filter(_.nonEmpty)
            List(  # 8. The Scala source path.
                ClassPath.jrt(release),
                #[ 1. The Java 9+ classpath (backed by the jrt:/ virtual system, if available) ]# ClassPathFactory.classesInPath(javaBootClassPath, expandStar = False),
                #[ 2. The Java bootstrap class path. ]# ClassPathFactory.contentsOfDirsInPath(javaExtDirs),
                #[ 3. The Java extension class path. ]# ClassPathFactory.classesInPath(javaUserClassPath, expandStar = True),
                #[ 4. The Java application class path. ]# ClassPathFactory.classesInPath(scalaBootClassPath, expandStar = False),
                #[ 5. The Scala boot class path. ]# ClassPathFactory.contentsOfDirsInPath(scalaExtDirs),
                #[ 6. The Scala extension class path. ]# ClassPathFactory.classesInPath(userClassPath, expandStar = True),
                #[ 7. The Scala application class path. ]# ClassPathFactory.sourcesInPath(sourcePath, precomputedSourcePackages)
            )

        lazy val containers: List[ClassPath] = basis.flatten.distinct

        override def toString: String =
            "\n      |object Calculated {\n      |  scalaHome            = %s\n      |  javaBootClassPath    = %s\n      |  javaExtDirs          = %s\n      |  javaUserClassPath    = %s\n      |  useJavaClassPath     = %s\n      |  scalaBootClassPath   = %s\n      |  scalaExtDirs         = %s\n      |  userClassPath        = %s\n      |  sourcePath           = %s\n      |}".trim.stripMargin.format(
                scalaHome,
                ppcp(javaBootClassPath),
                ppcp(javaExtDirs),
                ppcp(javaUserClassPath),
                useJavaClassPath,
                ppcp(scalaBootClassPath),
                ppcp(scalaExtDirs),
                ppcp(userClassPath),
                ppcp(sourcePath)
            )

    lazy val result: ClassPath =
        val cp = ClassPath.aggregate(Calculated.containers)
        if (settings.YlogClasspath.value):
            Console.println:
                "Classpath built from " + settings.userSetSettings(ctx.settingsState).mkString("(", " ", ")")
            Console.println("Defaults: " + PathResolver.Defaults)
            Console.println("Calculated: " + Calculated)
            val xs = (Calculated.basis `drop` 2).flatten.distinct
            println("After java boot/extdirs classpath has %d entries:" `format` xs.size)
            xs `foreach` (x => println("  " + x))
        cp
