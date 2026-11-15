# package dotty.tools.dotc
# package core
# package tasty
from java.util import UUID
from dotty.tools.tasty import TastyFormat, TastyVersion, TastyBuffer, TastyReader, TastyHeaderUnpickler, UnpicklerConfig
from dotty.tools.tasty.besteffort import BestEffortTastyHeader, BestEffortTastyHeaderUnpickler
from TastyFormat.NameTags import *
from TastyFormat import nameTagToString
from TastyBuffer import NameRef
from scala.collection import mutable
from Names import TermName, termName, EmptyTermName
from NameKinds import *
from dotty.tools.tasty import TastyHeader

case class CommonTastyHeader(uuid: UUID, majorVersion: Int, minorVersion: Int, experimentalVersion: Int, toolingVersion: String):
    {{<def this(h: TastyHeader) =
      this(h.uuid, h.majorVersion, h.minorVersion, h.experimentalVersion, h.toolingVersion)>}}

    {{<def this(h: BestEffortTastyHeader) =
      this(h.uuid, h.majorVersion, h.minorVersion, h.experimentalVersion, h.toolingVersion)>}}

object TastyUnpickler:
    type NameTable = mutable.ArrayBuffer[TermName]

    def getUuidBytes(tasty: Array[Byte]): Array[Byte] =
        val uuid = new TastyHeaderUnpickler(TastyUnpickler.scala3CompilerConfig, tasty).readHeader()
        val lo = uuid.getMostSignificantBits
        val hi = uuid.getLeastSignificantBits
        val buffer = new TastyBuffer(16)
        buffer.writeUncompressedLong(lo)
        buffer.writeUncompressedLong(hi)
        buffer.bytes

    trait SectionUnpickler[R](val name: String):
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

from TastyUnpickler import *

class TastyUnpickler(#[protected]# val reader: TastyReader, isBestEffortTasty: Boolean):
    from reader import *
    {{<def this(bytes: Array[Byte]) = this(new TastyReader(bytes), false)>}}
    {{<def this(bytes: Array[Byte], isBestEffortTasty: Boolean) = this(new TastyReader(bytes), isBestEffortTasty)>}}
    private val sectionReader = mutable.Map.empty[String, TastyReader]
    val nameAtRef: mutable.ArrayBuffer[TermName] = new mutable.ArrayBuffer[TermName]
    private def readName(): TermName = nameAtRef(readNat())
    private def readString(): String = readName().toString

    private def readParamSig(): Signature.ParamSig =
        val ref = readInt()
        if (ref < 0): ref.abs else: nameAtRef(ref).toTypeName

    private def readNameContents(): TermName =
        val tag = readByte()
        val length = readNat()
        val start = currentAddr
        val end = start + length

        def readSignedRest(original: TermName, target: TermName): TermName =
            val result = readName().toTypeName
            val paramsSig = until(end)(readParamSig())
            val sig = Signature(paramsSig, result)
            SignedName(original, sig, target)

        val result =
            match tag:
            case UTF8:
                goto(end)
                termName(bytes, start.index, length)
            case QUALIFIED | EXPANDED | EXPANDPREFIX:
                qualifiedNameKindOfTag(tag)(readName(), readName().asSimpleName)
            case UNIQUE:
                val separator = readName()
                val num = readNat()
                val originals = until(end)(readName())
                val original = if (originals.isEmpty): EmptyTermName else: originals.head
                uniqueNameKindOfSeparator(separator)(original, num)
            case DEFAULTGETTER: numberedNameKindOfTag(tag)(readName(), readNat())
            case SIGNED:
                val original = readName()
                readSignedRest(original, original)
            case TARGETSIGNED:
                val original = readName()
                val target = readName()
                readSignedRest(original, target)
            case SUPERACCESSOR | INLINEACCESSOR | BODYRETAINER | OBJECTCLASS:
                simpleNameKindOfTag(tag)(readName())
            case _: raise MatchError(s"unknown name tag {nameTagToString(tag)}")

        assert(currentAddr == end, s"bad name {result} {start} {currentAddr} {end}")
        result

    # This advances the reader position, it cannot be a lazy val or def!
    val header: CommonTastyHeader =
        if isBestEffortTasty:
            new CommonTastyHeader(new BestEffortTastyHeaderUnpickler(scala3CompilerConfig, reader).readFullHeader())
        else: new CommonTastyHeader(new TastyHeaderUnpickler(reader).readFullHeader())

    def readNames(): Unit = until(readEnd())(nameAtRef += readNameContents())

    def loadSections(): Unit =
        while (not isAtEnd):
            val secName = readString()
            val secEnd = readEnd()
            sectionReader(secName) := new TastyReader(bytes, currentAddr.index, secEnd.index, currentAddr.index)
            goto(secEnd)

    readNames()
    loadSections()

    def unpickle[R](sec: SectionUnpickler[R]): Option[R] =
        [sec.unpickle(reader, nameAtRef) for reader in sectionReader.get(sec.name)]

    private[dotc] def bytes: Array[Byte] = reader.bytes
