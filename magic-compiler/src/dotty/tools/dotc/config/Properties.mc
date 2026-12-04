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
