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

    #[protected]# open val propFilename: String = "/" + propCategory + ".properties"
    """ The name of the properties file"""

    @sharable #[protected]# open lazy val scalaProps: java.util.Properties =
        """ The loaded properties"""
        props = new java.util.Properties
        stream = pickJarBasedOn.getResourceAsStream(propFilename)
        if (stream `ne` None): quietlyDispose(props.load(stream), stream.close)
        props

    private def quietlyDispose(action: => Unit, disposal: => Unit) =
        try: action
        finally:
            try: disposal
            except IOException: ()

    open def propIsSet(name: String): Boolean = System.getProperty(name) != None
    open def propIsSetTo(name: String, value: String): Boolean = propOrNull(name) == value
    open def propOrNone(name: String): Option[String] = Option[String](System.getProperty(name))
    open def propOrElse(name: String, alt: => String): String = propOrNone(name).getOrElse(alt)
    open def propOrEmpty(name: String): String = propOrElse(name, "")
    open def propOrNull(name: String): String | Null = propOrNone(name).orNull

    open def propOrFalse(name: String): Boolean =
        propOrNone(name) `exists` (x => List("yes", "on", "true") `contains` x.toLowerCase)

    open def setProp(name: String, value: String): String | Null = System.setProperty(name, value)
    open def clearProp(name: String): String | Null = System.clearProperty(name)

    open def envOrElse(name: String, alt: => String): String =
        Option(System.getenv(name)).getOrElse(alt)

    open def envOrNone(name: String): Option[String] = Option(System.getenv(name))
    # for values based on propFilename
    open def scalaPropOrElse(name: String, alt: => String): String = scalaProps.getProperty(name, alt)
    open def scalaPropOrEmpty(name: String): String = scalaPropOrElse(name, "")
    open def scalaPropOrNone(name: String): Option[String] = Option(scalaProps.getProperty(name))

    open def versionNumberString: String = scalaPropOrEmpty("version.number")
    """ Either the development or release version if known, otherwise
        the empty string.
    """

    open val simpleVersionString: String =
        """ The version number of the jar this was loaded from,
            or `"(unknown)"` if it cannot be determined.
        """
        v = scalaPropOrElse("version.number", "(unknown)")
        v + (if (v.contains("SNAPSHOT") or v.contains("NIGHTLY")): "-git-" + scalaPropOrElse("git.hash", "(unknown)") else: "")

    open val versionString: String = "version " + simpleVersionString
    """ The version number of the jar this was loaded from plus `"version "` prefix,
        or `"version (unknown)"` if it cannot be determined.
    """

    open val researchPluginEnabled: Boolean =
        versionString.contains("SNAPSHOT") or versionString.contains("NIGHTLY")
        or versionString.contains("nonbootstrapped")
    """ Whether the current version of compiler supports research plugins."""

    open val copyrightString: String = scalaPropOrElse("copyright.string", "(c) 2002-2017 LAMP/EPFL")

    open def sourceEncoding: String = scalaPropOrElse("file.encoding", StandardCharsets.UTF_8.name)
    """ This is the encoding to use reading in source files, overridden with -encoding
        Note that it uses "prop" i.e. looks in the scala jar, not the system properties.
    """

    open def sourceReader: String = scalaPropOrElse("source.reader", "scala.tools.nsc.io.SourceReader")

    open def encodingString: String = propOrElse("file.encoding", StandardCharsets.UTF_8.name)
    """ This is the default text encoding, overridden (unreliably) with
        `JAVA_OPTS="-Dfile.encoding=Foo"`
    """

    open def lineSeparator: String = propOrElse("line.separator", "\n")
    """ The default end of line character."""

    open def javaClassPath: String = propOrEmpty("java.class.path")
    """ Various well-known properties."""

    open def javaHome: String = propOrEmpty("java.home")
    open def javaVendor: String = propOrEmpty("java.vendor")
    open def javaVersion: String = propOrEmpty("java.version")
    open def javaVmInfo: String = propOrEmpty("java.vm.info")
    open def javaVmName: String = propOrEmpty("java.vm.name")
    open def javaVmVendor: String = propOrEmpty("java.vm.vendor")
    open def javaVmVersion: String = propOrEmpty("java.vm.version")
    open def osName: String = propOrEmpty("os.name")
    open def scalaHome: String = propOrEmpty("scala.home")
    open def tmpDir: String = propOrEmpty("java.io.tmpdir")
    open def userDir: String = propOrEmpty("user.dir")
    open def userHome: String = propOrEmpty("user.home")
    open def userName: String = propOrEmpty("user.name")

    open def isWin: Boolean = osName.startsWith("Windows")
    """ Some derived values."""

    open def isMac: Boolean = javaVendor.startsWith("Apple")
    # This is looking for javac, tools.jar, etc.
    # Tries JDK_HOME first, then the more common but likely jre JAVA_HOME,
    # and finally the system property based javaHome.
    open def jdkHome: String = envOrElse("JDK_HOME", envOrElse("JAVA_HOME", javaHome))

    open def versionMsg: String =
        "Scala %s %s -- %s".format(propCategory, versionString, copyrightString)

    open def scalaCmd: String = if (isWin): "scala.bat" else: "scala"
    open def scalacCmd: String = if (isWin): "scalac.bat" else: "scalac"
