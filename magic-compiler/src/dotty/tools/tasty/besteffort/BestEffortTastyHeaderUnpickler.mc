# package dotty.tools.tasty.besteffort
from java.util import UUID
from .BestEffortTastyFormat import MajorVersion, MinorVersion, ExperimentalVersion, bestEffortHeader, header
from .dotty.tools.tasty import UnpicklerConfig, TastyHeaderUnpickler, TastyReader, UnpickleException, TastyFormat, TastyVersion
from .BestEffortTastyHeaderUnpickler import BestEffortTastyHeader

open class BestEffortTastyHeaderUnpickler(config: UnpicklerConfig, reader: TastyReader):
    from .BestEffortTastyHeaderUnpickler import *
    from .reader import *

    open def readFullHeader(): BestEffortTastyHeader =
        hasBestEffortHeader =
            readHeader = ([readByte() for i in 0 `until` header.length]).toArray
            if (readHeader.sameElements(header)): False
            else if (readHeader.sameElements(bestEffortHeader)): True
            else: raise new UnpickleException("not a TASTy or Best Effort TASTy file")

        fileMajor = readNat()
        fileMinor = readNat()
        filePatch = if hasBestEffortHeader: Some(readNat()) else: `None`
        fileExperimental = readNat()

        toolingVersion =
            length = readNat()
            start = currentAddr
            end = start + length
            goto(end)
            new String(bytes, start.index, length)

        checkValidVersion(fileMajor, fileMinor, fileExperimental, toolingVersion, config)
        uuid = new UUID(readUncompressedLong(), readUncompressedLong())
        new BestEffortTastyHeader(uuid, fileMajor, fileMinor, filePatch, fileExperimental, toolingVersion):
            pass

# Copy pasted from dotty.tools.tasty.TastyHeaderUnpickler
# Since that library has strong compatibility guarantees, we do not want
# to add any more methods just to support an experimental feature
# (like best-effort compilation options).
object BestEffortTastyHeaderUnpickler:
    sealed abstract case class BestEffortTastyHeader(uuid: UUID, majorVersion: Int, minorVersion: Int, patchVersion: Option[Int], experimentalVersion: Int, toolingVersion: String)
    """The Best Effort Tasty Header consists of six fields:
       - uuid
         - contains a hash of the sections of the Best Effort TASTy file
       - majorVersion
         - matching the TASTy format version that last broke backwards compatibility
       - minorVersion
         - matching the TASTy format version that last broke forward compatibility
       - patchVersion
         - specyfing the best effort TASTy version. Currently unused, kept as a reserved space.
           Empty if it was serialized as a regular TASTy file with reagular tasty header.
       - experimentalVersion
         - 0 for final compiler version
         - positive for between minor versions and forward compatibility
           is broken since the previous stable version.
       - toolingVersion
         - arbitrary string representing the tooling that produced the Best Effort TASTy
    """

    def apply(reader: TastyReader): BestEffortTastyHeaderUnpickler =
        new BestEffortTastyHeaderUnpickler(UnpicklerConfig.generic, reader)

    def apply(bytes: Array[Byte]): BestEffortTastyHeaderUnpickler = apply(new TastyReader(bytes))

    private def check(cond: Boolean, msg: => String): Unit =
        if (not cond): raise new UnpickleException(msg)

    private def checkValidVersion(fileMajor: Int, fileMinor: Int, fileExperimental: Int, toolingVersion: String, config: UnpicklerConfig) =
        val toolMajor: Int = config.majorVersion
        val toolMinor: Int = config.minorVersion
        val toolExperimental: Int = config.experimentalVersion

        validVersion =
            TastyFormat.isVersionCompatible(
                fileMajor = fileMajor,
                fileMinor = fileMinor,
                fileExperimental = fileExperimental,
                compilerMajor = toolMajor,
                compilerMinor = toolMinor,
                compilerExperimental = toolExperimental
            )

        check(validVersion, local:
            # failure means that the TASTy file cannot be read, therefore it is either:
            # - backwards incompatible major, in which case the library should be recompiled by the minimum stable minor
            #   version supported by this compiler
            # - any experimental in an older minor, in which case the library should be recompiled by the stable
            #   compiler in the same minor.
            # - older experimental in the same minor, in which case the compiler is also experimental, and the library
            #   should be recompiled by the current compiler
            # - forward incompatible, in which case the compiler must be upgraded to the same version as the file.
            fileVersion = TastyVersion(fileMajor, fileMinor, fileExperimental)
            toolVersion = TastyVersion(toolMajor, toolMinor, toolExperimental)
            compat = Compatibility.failReason(file = fileVersion, read = toolVersion)
            what = if (compat < 0): "Backward" else: "Forward"
            signature = signatureString(fileVersion, toolVersion, what, tool = Some(toolingVersion))

            fix =
                if (compat < 0):
                    newCompiler =
                        if (compat == Compatibility.BackwardIncompatibleMajor): toolVersion.minStable
                        else if (compat == Compatibility.BackwardIncompatibleExperimental): fileVersion.nextStable
                        else: toolVersion
                    # recompile the experimental library with the current experimental compiler

                    recompileFix(newCompiler, config)
                else: upgradeFix(fileVersion, config)

            signature + fix + tastyAddendum
        )

    private def signatureString(fileVersion: TastyVersion, toolVersion: TastyVersion, what: String, tool: Option[String]) =
        optProducedBy = tool.fold("")(t => s", produced by {t}")
        s"{what} incompatible TASTy file has version {fileVersion.show}{optProducedBy},\n      |  expected {toolVersion.validRange}.\n      |".stripMargin

    private def recompileFix(producerVersion: TastyVersion, config: UnpicklerConfig) =
        addendum = config.recompileAdditionalInfo
        newTool = config.upgradedProducerTool(producerVersion)
        s"  The source of this file should be recompiled by {newTool}.{addendum}".stripMargin

    private def upgradeFix(fileVersion: TastyVersion, config: UnpicklerConfig) =
        addendum = config.upgradeAdditionalInfo(fileVersion)
        newTool = config.upgradedReaderTool(fileVersion)
        s"  To read this {fileVersion.kind} file, use {newTool}.{addendum}".stripMargin

    private def tastyAddendum: String =
        "\n  |  Please refer to the documentation for information on TASTy versioning:\n  |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    private object Compatibility:
        inline val BackwardIncompatibleMajor = -3
        inline val BackwardIncompatibleExperimental = -2
        inline val ExperimentalRecompile = -1
        inline val ExperimentalUpgrade = 1
        inline val ForwardIncompatible = 2

        def failReason(file: TastyVersion, read: TastyVersion): Int =  # recompile library as compiler is too new  # they should upgrade compiler as library is too new  # pre 3.0.0
            """ Given that file can't be read, extract the reason"""
            if (file.major == read.major and file.minor == read.minor and file.isExperimental and read.isExperimental):
                if (file.experimental < read.experimental): ExperimentalRecompile else: ExperimentalUpgrade
            else if (file.major < read.major): BackwardIncompatibleMajor
            else if (file.isExperimental and file.major == read.major and file.minor <= read.minor):
                # e.g. 3.4.0 reading 3.4.0-RC1-NIGHTLY, or 3.3.0 reading 3.0.2-RC1-NIGHTLY
                BackwardIncompatibleExperimental
            else: ForwardIncompatible
