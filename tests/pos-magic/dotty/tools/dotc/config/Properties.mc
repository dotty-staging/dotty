# package dotty.tools
# package dotc
# package config
from scala.annotation.internal import sharable
from java.io import IOException
from java.util.jar import Attributes
from java.nio.charset import StandardCharsets

object Properties extends PropertiesTrait:
    """ Loads `compiler.properties` from the jar."""
    #[protected]# def propCategory: String = "compiler"
    #[protected]# def pickJarBasedOn: Class[PropertiesTrait] = classOf[PropertiesTrait]

    @sharable val ScalaCompilerVersion: Attributes.Name = new Attributes.Name("Scala-Compiler-Version")
    """ Scala manifest attributes."""

trait PropertiesTrait:
    #[protected]# def propCategory: String  # specializes the remainder of the values
    #[protected]# def pickJarBasedOn: Class[?]  # props file comes from jar containing this

    #[protected]# val propFilename: String = "/" + propCategory + ".properties"
    """ The name of the properties file"""

    @sharable #[protected]# lazy val scalaProps: java.util.Properties =
        """ The loaded properties"""
        val props = new java.util.Properties
        val stream = pickJarBasedOn.getResourceAsStream(propFilename)
        if (stream `ne` None): quietlyDispose(props.load(stream), stream.close)
        props

    private def quietlyDispose(action: => Unit, disposal: => Unit) =
        try: action
        finally:
            try: disposal
            except IOException: ()

    def propIsSet(name: String): Boolean = System.getProperty(name) != None
    def propIsSetTo(name: String, value: String): Boolean = propOrNull(name) == value
    def propOrNone(name: String): Option[String] = Option[String](System.getProperty(name))
    def propOrElse(name: String, alt: => String): String = propOrNone(name).getOrElse(alt)
    def propOrEmpty(name: String): String = propOrElse(name, "")
    def propOrNull(name: String): String | Null = propOrNone(name).orNull

    def propOrFalse(name: String): Boolean =
        propOrNone(name) `exists` (x => List("yes", "on", "true") `contains` x.toLowerCase)

    def setProp(name: String, value: String): String | Null = System.setProperty(name, value)
    def clearProp(name: String): String | Null = System.clearProperty(name)
    def envOrElse(name: String, alt: => String): String = Option(System.getenv(name)).getOrElse(alt)
    def envOrNone(name: String): Option[String] = Option(System.getenv(name))
    # for values based on propFilename
    def scalaPropOrElse(name: String, alt: => String): String = scalaProps.getProperty(name, alt)
    def scalaPropOrEmpty(name: String): String = scalaPropOrElse(name, "")
    def scalaPropOrNone(name: String): Option[String] = Option(scalaProps.getProperty(name))

    def versionNumberString: String = scalaPropOrEmpty("version.number")
    """ Either the development or release version if known, otherwise
        the empty string.
    """

    val simpleVersionString: String =
        """ The version number of the jar this was loaded from,
            or `"(unknown)"` if it cannot be determined.
        """
        val v = scalaPropOrElse("version.number", "(unknown)")
        v + (if (v.contains("SNAPSHOT") or v.contains("NIGHTLY")): "-git-" + scalaPropOrElse("git.hash", "(unknown)") else: "")

    val versionString: String = "version " + simpleVersionString
    """ The version number of the jar this was loaded from plus `"version "` prefix,
        or `"version (unknown)"` if it cannot be determined.
    """

    val researchPluginEnabled: Boolean =
        """ Whether the current version of compiler supports research plugins."""
        versionString.contains("SNAPSHOT") or versionString.contains("NIGHTLY")
        or versionString.contains("nonbootstrapped")

    val copyrightString: String = scalaPropOrElse("copyright.string", "(c) 2002-2017 LAMP/EPFL")

    def sourceEncoding: String = scalaPropOrElse("file.encoding", StandardCharsets.UTF_8.name)
    """ This is the encoding to use reading in source files, overridden with -encoding
        Note that it uses "prop" i.e. looks in the scala jar, not the system properties.
    """

    def sourceReader: String = scalaPropOrElse("source.reader", "scala.tools.nsc.io.SourceReader")

    def encodingString: String = propOrElse("file.encoding", StandardCharsets.UTF_8.name)
    """ This is the default text encoding, overridden (unreliably) with
        `JAVA_OPTS="-Dfile.encoding=Foo"`
    """

    def lineSeparator: String = propOrElse("line.separator", "\n")
    """ The default end of line character."""

    def javaClassPath: String = propOrEmpty("java.class.path")
    """ Various well-known properties."""

    def javaHome: String = propOrEmpty("java.home")
    def javaVendor: String = propOrEmpty("java.vendor")
    def javaVersion: String = propOrEmpty("java.version")
    def javaVmInfo: String = propOrEmpty("java.vm.info")
    def javaVmName: String = propOrEmpty("java.vm.name")
    def javaVmVendor: String = propOrEmpty("java.vm.vendor")
    def javaVmVersion: String = propOrEmpty("java.vm.version")
    def osName: String = propOrEmpty("os.name")
    def scalaHome: String = propOrEmpty("scala.home")
    def tmpDir: String = propOrEmpty("java.io.tmpdir")
    def userDir: String = propOrEmpty("user.dir")
    def userHome: String = propOrEmpty("user.home")
    def userName: String = propOrEmpty("user.name")

    def isWin: Boolean = osName.startsWith("Windows")
    """ Some derived values."""

    def isMac: Boolean = javaVendor.startsWith("Apple")
    # This is looking for javac, tools.jar, etc.
    # Tries JDK_HOME first, then the more common but likely jre JAVA_HOME,
    # and finally the system property based javaHome.
    def jdkHome: String = envOrElse("JDK_HOME", envOrElse("JAVA_HOME", javaHome))
    def versionMsg: String = "Scala %s %s -- %s".format(propCategory, versionString, copyrightString)
    def scalaCmd: String = if (isWin): "scala.bat" else: "scala"
    def scalacCmd: String = if (isWin): "scalac.bat" else: "scalac"
