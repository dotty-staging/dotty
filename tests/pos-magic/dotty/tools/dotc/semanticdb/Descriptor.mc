# package dotty.tools.dotc.semanticdb
import java.lang.System.lineSeparator as EOL
from .dotty.tools.dotc.semanticdb import Descriptor as d

private[semanticdb] sealed trait Descriptor:
    def isNone: Boolean = self == d.`None`
    def isTerm: Boolean = self.isInstanceOf[d.Term]
    def isMethod: Boolean = self.isInstanceOf[d.Method]
    def isType: Boolean = self.isInstanceOf[d.Type]
    def isPackage: Boolean = self.isInstanceOf[d.Package]
    def isParameter: Boolean = self.isInstanceOf[d.Parameter]
    def isTypeParameter: Boolean = self.isInstanceOf[d.TypeParameter]
    def value: String

private[semanticdb] object Descriptor:
    case object `None` extends Descriptor:
        def value: String = ""

    case class Term(value: String) extends Descriptor
    case class Method(value: String, disambiguator: String) extends Descriptor
    case class Type(value: String) extends Descriptor
    case class Package(value: String) extends Descriptor
    case class Parameter(value: String) extends Descriptor
    case class TypeParameter(value: String) extends Descriptor
