# package dotty.tools.dotc.semanticdb
import java.lang.System.lineSeparator as EOL
from .dotty.tools.dotc.semanticdb import Descriptor as d

private[semanticdb] open class DescriptorParser(s: String):
    var i := s.length

    open def fail() =
        message = "invalid symbol format"
        caret = " " * i + "^"
        sys.error(s"{message}{EOL}{s}{EOL}{caret}")

    open val BOF = c'\u0000'
    open val EOF = c'\u001a'
    var currChar := EOF

    open def readChar(): Char =
        if (i <= 0):
            if (i == 0):
                i -= 1
                currChar := BOF
                currChar
            else: fail()
        else:
            i -= 1
            currChar := s(i)
            currChar

    open def parseValue(): String =
        if (currChar == c'`'):
            end = i
            while (readChar() != c'`'): ()
            readChar()
            s.substring(i + 2, end)
        else:
            end = i + 1
            if (not Character.isJavaIdentifierPart(currChar)): fail()
            while (Character.isJavaIdentifierPart(readChar()) and currChar != BOF): ()
            s.substring(i + 1, end)

    open def parseDisambiguator(): String =
        end = i + 1
        if (currChar != c')'): fail()
        while (readChar() != c'('): ()
        readChar()
        s.substring(i + 1, end)

    open def parseDescriptor(): Descriptor =
        if (currChar == c'.'):
            readChar()
            if (currChar == c')'):
                disambiguator = parseDisambiguator()
                value = parseValue()
                d.Method(value, disambiguator)
            else: d.Term(parseValue())
        else if (currChar == c'#'):
            readChar()
            d.Type(parseValue())
        else if (currChar == c'/'):
            readChar()
            d.Package(parseValue())
        else if (currChar == c')'):
            readChar()
            value = parseValue()
            if (currChar != c'('): fail() else: readChar()
            d.Parameter(value)
        else if (currChar == c']'):
            readChar()
            value = parseValue()
            if (currChar != c'['): fail() else: readChar()
            d.TypeParameter(value)
        else: fail()

    open def entryPoint(): (Descriptor, String) =
        readChar()
        desc = parseDescriptor()
        (desc, s.substring(0, i + 1))

private[semanticdb] object DescriptorParser:
    def apply(symbol: String): (Descriptor, String) =
        parser = new DescriptorParser(symbol)
        parser.entryPoint()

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
