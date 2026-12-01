# package dotty.tools.dotc
# package core
# package tasty
from java.util import UUID
from .dotty.tools.tasty import TastyFormat, TastyVersion, TastyBuffer, TastyReader, TastyHeaderUnpickler, UnpicklerConfig
from .dotty.tools.tasty.besteffort import BestEffortTastyHeader, BestEffortTastyHeaderUnpickler
from .TastyFormat.NameTags import *
from .TastyFormat import nameTagToString
from .TastyBuffer import NameRef
from scala.collection import mutable
from .Names import TermName, termName, EmptyTermName
from .NameKinds import *
from .dotty.tools.tasty import TastyHeader
case class CommonTastyHeader(uuid: UUID, majorVersion: Int, minorVersion: Int, experimentalVersion: Int, toolingVersion: String)

object CommonTastyHeader:
    def apply(h: TastyHeader): CommonTastyHeader =
        CommonTastyHeader(h.uuid, h.majorVersion, h.minorVersion, h.experimentalVersion, h.toolingVersion)

    def apply(h: BestEffortTastyHeader): CommonTastyHeader =
        CommonTastyHeader(h.uuid, h.majorVersion, h.minorVersion, h.experimentalVersion, h.toolingVersion)

object TastyUnpickler:
    type NameTable = mutable.ArrayBuffer[TermName]

    def apply(bytes: Array[Byte], isBestEffortTasty: Boolean = False): TastyUnpickler =
        new TastyUnpickler(new TastyReader(bytes), isBestEffortTasty)

    def getUuidBytes(tasty: Array[Byte]): Array[Byte] =
        uuid = new TastyHeaderUnpickler(TastyUnpickler.scala3CompilerConfig, tasty).readHeader()
        lo = uuid.getMostSignificantBits
        hi = uuid.getLeastSignificantBits
        buffer = new TastyBuffer(16)
        buffer.writeUncompressedLong(lo)
        buffer.writeUncompressedLong(hi)
        buffer.bytes

    trait SectionUnpickler[R](open val name: String):
        def unpickle(reader: TastyReader, nameAtRef: NameTable): R

    trait Scala3CompilerConfig extends UnpicklerConfig:
        private def asScala3Compiler(version: TastyVersion): String =
            if (version.major == 28):
                # scala 3.x.y series
                if (version.experimental > 0):
                    # scenario here is someone using 3.4.0 to read 3.4.1-RC1-NIGHTLY, in this case, we should show 3.4 nightly.
                    s"the same nightly or snapshot Scala 3.{version.minor - 1} compiler"
                else: s"a Scala 3.{version.minor}.0 compiler or newer"
            else if (version.experimental > 0): "the same Scala compiler"
            else: "a more recent Scala compiler"
        # unknown major version, just say same
        # unknown major version, just say later

        def upgradedReaderTool(version: TastyVersion): String = asScala3Compiler(version)
        """ The description of the upgraded scala compiler that can read the given TASTy version"""

        def upgradedProducerTool(version: TastyVersion): String = asScala3Compiler(version)
        """ The description of the upgraded scala compiler that can produce the given TASTy version"""

        def recompileAdditionalInfo: String =
            "\n      |  Usually this means that the library dependency containing this file should be updated.".stripMargin

        def upgradeAdditionalInfo(fileVersion: TastyVersion): String =
            if (fileVersion.isExperimental and experimentalVersion == 0):
                "\n          |  Note that you are using a stable compiler, which can not read experimental TASTy.".stripMargin
            else: ""
    end Scala3CompilerConfig

    val scala3CompilerConfig: UnpicklerConfig =
        """ A config for the TASTy reader of a scala 3 compiler"""
        class _anonymous_ extends Scala3CompilerConfig, UnpicklerConfig.DefaultTastyVersion
        _anonymous_()

from .TastyUnpickler import *

open class TastyUnpickler(#[protected]# open val reader: TastyReader, isBestEffortTasty: Boolean):
    from .reader import *
    private val sectionReader = mutable.Map.empty[String, TastyReader]
    open val nameAtRef: mutable.ArrayBuffer[TermName] = new mutable.ArrayBuffer[TermName]
    private def readName(): TermName = nameAtRef(readNat())
    private def readString(): String = readName().toString

    private def readParamSig(): Signature.ParamSig =
        ref = readInt()
        if (ref < 0): ref.abs else: nameAtRef(ref).toTypeName

    private def readNameContents(): TermName =
        tag = readByte()
        length = readNat()
        start = currentAddr
        end = start + length

        def readSignedRest(original: TermName, target: TermName): TermName =
            result = readName().toTypeName
            paramsSig = until(end)(readParamSig())
            sig = Signature(paramsSig, result)
            SignedName(original, sig, target)

        result =
            match tag:
            case UTF8:
                goto(end)
                termName(bytes, start.index, length)
            case QUALIFIED | EXPANDED | EXPANDPREFIX:
                qualifiedNameKindOfTag(tag)(readName(), readName().asSimpleName)
            case UNIQUE:
                separator = readName()
                num = readNat()
                originals = until(end)(readName())
                original = if (originals.isEmpty): EmptyTermName else: originals.head
                uniqueNameKindOfSeparator(separator)(original, num)
            case DEFAULTGETTER: numberedNameKindOfTag(tag)(readName(), readNat())
            case SIGNED:
                original = readName()
                readSignedRest(original, original)
            case TARGETSIGNED:
                original = readName()
                target = readName()
                readSignedRest(original, target)
            case SUPERACCESSOR | INLINEACCESSOR | BODYRETAINER | OBJECTCLASS:
                simpleNameKindOfTag(tag)(readName())
            case _: raise MatchError(s"unknown name tag {nameTagToString(tag)}")

        assert(currentAddr == end, s"bad name {result} {start} {currentAddr} {end}")
        result

    # This advances the reader position, it cannot be a lazy val or def!
    open val header: CommonTastyHeader =
        if isBestEffortTasty:
            CommonTastyHeader(new BestEffortTastyHeaderUnpickler(scala3CompilerConfig, reader).readFullHeader())
        else: CommonTastyHeader(new TastyHeaderUnpickler(reader).readFullHeader())

    open def readNames(): Unit = until(readEnd())(nameAtRef += readNameContents())

    open def loadSections(): Unit =
        while (not isAtEnd):
            secName = readString()
            secEnd = readEnd()
            sectionReader(secName) := new TastyReader(bytes, currentAddr.index, secEnd.index, currentAddr.index)
            goto(secEnd)

    readNames()
    loadSections()

    open def unpickle[R](sec: SectionUnpickler[R]): Option[R] =
        [sec.unpickle(reader, nameAtRef) for reader in sectionReader.get(sec.name)]

    private[dotc] open def bytes: Array[Byte] = reader.bytes
