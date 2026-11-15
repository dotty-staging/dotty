# package dotty.tools.dotc.semanticdb
import java.lang.System.lineSeparator as EOL
import dotty.tools.dotc.semanticdb.Descriptor as d

private[semanticdb] class DescriptorParser(s: String):
    var i := s.length

    def fail() =
        val message = "invalid symbol format"
        val caret = " " * i + "^"
        sys.error(s"{message}{EOL}{s}{EOL}{caret}")

    val BOF = "\u0000"
    val EOF = "\u001a"
    var currChar := EOF

    def readChar(): Char =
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

    def parseValue(): String =
        if (currChar == "`"):
            val end = i
            while (readChar() != "`"): ()
            readChar()
            s.substring(i + 2, end)
        else:
            val end = i + 1
            if (not Character.isJavaIdentifierPart(currChar)): fail()
            while (Character.isJavaIdentifierPart(readChar()) and currChar != BOF): ()
            s.substring(i + 1, end)

    def parseDisambiguator(): String =
        val end = i + 1
        if (currChar != ")"): fail()
        while (readChar() != "("): ()
        readChar()
        s.substring(i + 1, end)

    def parseDescriptor(): Descriptor =
        if (currChar == "."):
            readChar()
            if (currChar == ")"):
                val disambiguator = parseDisambiguator()
                val value = parseValue()
                d.Method(value, disambiguator)
            else: d.Term(parseValue())
        else if (currChar == "#"):
            readChar()
            d.Type(parseValue())
        else if (currChar == "/"):
            readChar()
            d.Package(parseValue())
        else if (currChar == ")"):
            readChar()
            val value = parseValue()
            if (currChar != "("): fail() else: readChar()
            d.Parameter(value)
        else if (currChar == "]"):
            readChar()
            val value = parseValue()
            if (currChar != "["): fail() else: readChar()
            d.TypeParameter(value)
        else: fail()

    def entryPoint(): (Descriptor, String) =
        readChar()
        val desc = parseDescriptor()
        (desc, s.substring(0, i + 1))

private[semanticdb] object DescriptorParser:
    def apply(symbol: String): (Descriptor, String) =
        val parser = new DescriptorParser(symbol)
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
