# package dotty.tools.dotc.core.tasty
from .org.junit.Assert import *
from .org.junit import Test, Ignore
from .dotty.tools.tasty.TastyFormat import *
from .dotty.tools.tasty.TastyBuffer import *
from .dotty.tools.tasty import TastyBuffer
from .dotty.tools.tasty import TastyReader
from .dotty.tools.tasty import UnpickleException
from .dotty.tools.tasty import TastyHeaderUnpickler
from .dotty.tools.tasty import TastyVersion
from .dotty.tools.tasty import UnpicklerConfig

class TastyHeaderUnpicklerTest:
    from .TastyHeaderUnpicklerTest import *

    @Test def okThisCompilerReadsItself: Unit =
        file = TastyVersion(MajorVersion, MinorVersion, ExperimentalVersion)
        read = TastyVersion(MajorVersion, MinorVersion, ExperimentalVersion)
        runTest(file, read, "Scala (current)")

    @Test def okExperimentalCompilerReadsItself: Unit =
        file = TastyVersion(MajorVersion, MinorVersion, 1)
        read = TastyVersion(MajorVersion, MinorVersion, 1)
        runTest(file, read, "Scala (current)")

    @Test def okStableCompilerReadsItself: Unit =
        file = TastyVersion(MajorVersion, MinorVersion, 0)
        read = TastyVersion(MajorVersion, MinorVersion, 0)
        runTest(file, read, "Scala (current)")

    @Test def okReadOldStableMinorFromStable: Unit =
        file = TastyVersion(28, 2, 0)
        read = TastyVersion(28, 3, 0)
        runTest(file, read, "Scala 3.2.2")

    @Test def okReadOldStableMinorFromExperimental: Unit =
        file = TastyVersion(28, 2, 0)
        read = TastyVersion(28, 3, 1)
        runTest(file, read, "Scala 3.2.2")

    @Test def failReadExperimentalFromStableSameMinor: Unit =
        file = TastyVersion(28, 4, 1)
        read = TastyVersion(28, 4, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.4.0-RC1-bin-SNAPSHOT")):
            "Backward incompatible TASTy file has version 28.4-experimental-1, produced by Scala 3.4.0-RC1-bin-SNAPSHOT,\n        |  expected stable TASTy from 28.0 to 28.4.\n        |  The source of this file should be recompiled by a Scala 3.4.0 compiler or newer.\n        |  Usually this means that the library dependency containing this file should be updated.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadExperimentalFromOldMinor: Unit =
        file = TastyVersion(28, 3, 1)
        read = TastyVersion(28, 4, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.2.1-RC1-bin-SNAPSHOT")):
            "Backward incompatible TASTy file has version 28.3-experimental-1, produced by Scala 3.2.1-RC1-bin-SNAPSHOT,\n        |  expected stable TASTy from 28.0 to 28.4.\n        |  The source of this file should be recompiled by a Scala 3.3.0 compiler or newer.\n        |  Usually this means that the library dependency containing this file should be updated.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadOldMajor: Unit =
        file = TastyVersion(27, 3, 0)
        read = TastyVersion(28, 3, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.0.0-M1")):
            "Backward incompatible TASTy file has version 27.3,\n        |  expected stable TASTy from 28.0 to 28.3.\n        |  The source of this file should be recompiled by a Scala 3.0.0 compiler or newer.\n        |  Usually this means that the library dependency containing this file should be updated.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadOldMajor_generic: Unit =
        # We check the generic version here because it will produce a different message.
        file = TastyVersion(27, 3, 0)
        read = TastyVersion(28, 3, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.0.0-M1", generic = True)):
            "Backward incompatible TASTy file has version 27.3,\n        |  expected stable TASTy from 28.0 to 28.3.\n        |  The source of this file should be recompiled by a later version.\n        |  Usually this means that the classpath entry of this file should be updated.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadOldExperimentalFromSameMinorWhileExperimental: Unit =
        file = TastyVersion(28, 4, 1)
        read = TastyVersion(28, 4, 2)
        expectUnpickleError(runTest(file, read, "Scala 3.3.3-RC1-NIGHTLY")):
            "Backward incompatible TASTy file has version 28.4-experimental-1, produced by Scala 3.3.3-RC1-NIGHTLY,\n        |  expected stable TASTy from 28.0 to 28.3, or exactly 28.4-experimental-2.\n        |  The source of this file should be recompiled by the same nightly or snapshot Scala 3.3 compiler.\n        |  Usually this means that the library dependency containing this file should be updated.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadOldExperimentalFromSameMinorWhileExperimental_generic: Unit =
        # We check the generic version here because it will produce a different message.
        file = TastyVersion(28, 4, 1)
        read = TastyVersion(28, 4, 2)
        expectUnpickleError(runTest(file, read, "Scala 3.3.3-RC1-NIGHTLY", generic = True)):
            "Backward incompatible TASTy file has version 28.4-experimental-1, produced by Scala 3.3.3-RC1-NIGHTLY,\n        |  expected stable TASTy from 28.0 to 28.3, or exactly 28.4-experimental-2.\n        |  The source of this file should be recompiled by a later version.\n        |  Usually this means that the classpath entry of this file should be updated.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerStableMinorFromStable: Unit =
        file = TastyVersion(28, 3, 0)
        read = TastyVersion(28, 2, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.3.1")):
            "Forward incompatible TASTy file has version 28.3, produced by Scala 3.3.1,\n        |  expected stable TASTy from 28.0 to 28.2.\n        |  To read this TASTy file, use a Scala 3.3.0 compiler or newer.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerStableMinorFromStable_generic: Unit =
        # We check the generic version here because it will produce a different message.
        file = TastyVersion(28, 3, 0)
        read = TastyVersion(28, 2, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.3.1", generic = True)):
            "Forward incompatible TASTy file has version 28.3, produced by Scala 3.3.1,\n        |  expected stable TASTy from 28.0 to 28.2.\n        |  To read this TASTy file, use a newer version of this tool compatible with TASTy 28.3.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerExperimentalMinorFromStable: Unit =
        file = TastyVersion(28, 3, 1)
        read = TastyVersion(28, 2, 0)
        expectUnpickleError(runTest(file, read, "Scala 3.2.2-RC1-NIGHTLY")):
            "Forward incompatible TASTy file has version 28.3-experimental-1, produced by Scala 3.2.2-RC1-NIGHTLY,\n        |  expected stable TASTy from 28.0 to 28.2.\n        |  To read this experimental TASTy file, use the same nightly or snapshot Scala 3.2 compiler.\n        |  Note that you are using a stable compiler, which can not read experimental TASTy.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerStableMajor: Unit =
        file = TastyVersion(29, 0, 0)
        read = TastyVersion(28, 3, 0)
        expectUnpickleError(runTest(file, read, "Scala 4.0.0")):
            "Forward incompatible TASTy file has version 29.0, produced by Scala 4.0.0,\n        |  expected stable TASTy from 28.0 to 28.3.\n        |  To read this TASTy file, use a more recent Scala compiler.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerExperimentalMajor: Unit =
        file = TastyVersion(29, 0, 1)
        read = TastyVersion(28, 3, 0)
        expectUnpickleError(runTest(file, read, "Scala 4.0.0-M1")):
            "Forward incompatible TASTy file has version 29.0-experimental-1, produced by Scala 4.0.0-M1,\n        |  expected stable TASTy from 28.0 to 28.3.\n        |  To read this experimental TASTy file, use the same Scala compiler.\n        |  Note that you are using a stable compiler, which can not read experimental TASTy.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerExperimentalMajor_generic: Unit =
        # We check the generic version here because it will produce a different message.
        file = TastyVersion(29, 0, 1)
        read = TastyVersion(28, 3, 0)
        expectUnpickleError(runTest(file, read, "Scala 4.0.0-M1", generic = True)):
            "Forward incompatible TASTy file has version 29.0-experimental-1, produced by Scala 4.0.0-M1,\n        |  expected stable TASTy from 28.0 to 28.3.\n        |  To read this experimental TASTy file, use the version of this tool compatible with TASTy 29.0-experimental-1.\n        |  Note that this tool does not support reading experimental TASTy.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadStableFromExperimentalSameMinor: Unit =
        file = TastyVersion(28, 4, 0)
        read = TastyVersion(28, 4, 1)  # 3.4.0-RC1-NIGHTLY
        expectUnpickleError(runTest(file, read, "Scala 3.4.2")):
            "Forward incompatible TASTy file has version 28.4, produced by Scala 3.4.2,\n        |  expected stable TASTy from 28.0 to 28.3, or exactly 28.4-experimental-1.\n        |  To read this TASTy file, use a Scala 3.4.0 compiler or newer.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerExperimentalFromExperimentalSameMinor: Unit =
        file = TastyVersion(28, 4, 2)
        read = TastyVersion(28, 4, 1)
        expectUnpickleError(runTest(file, read, "Scala 3.3.3-RC2-NIGHTLY")):
            "Forward incompatible TASTy file has version 28.4-experimental-2, produced by Scala 3.3.3-RC2-NIGHTLY,\n        |  expected stable TASTy from 28.0 to 28.3, or exactly 28.4-experimental-1.\n        |  To read this experimental TASTy file, use the same nightly or snapshot Scala 3.3 compiler.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

    @Test def failReadNewerExperimentalFromExperimentalSameMinor_generic: Unit =
        # We check the generic version here because it will produce a different message.
        file = TastyVersion(28, 4, 2)
        read = TastyVersion(28, 4, 1)
        expectUnpickleError(runTest(file, read, "Scala 3.3.3-RC2-NIGHTLY", generic = True)):
            "Forward incompatible TASTy file has version 28.4-experimental-2, produced by Scala 3.3.3-RC2-NIGHTLY,\n        |  expected stable TASTy from 28.0 to 28.3, or exactly 28.4-experimental-1.\n        |  To read this experimental TASTy file, use the version of this tool compatible with TASTy 28.4-experimental-2.\n        |  Please refer to the documentation for information on TASTy versioning:\n        |  https://docs.scala-lang.org/scala3/reference/language-versions/binary-compatibility.html".stripMargin

object TastyHeaderUnpicklerTest:
    def fillHeader(maj: Int, min: Int, exp: Int, compiler: String): TastyBuffer =
        compilerBytes = compiler.getBytes(java.nio.charset.StandardCharsets.UTF_8)
        buf = new TastyBuffer(header.length + 32 + compilerBytes.length)
        for ch in header: buf.writeByte(ch.toByte)
        buf.writeNat(maj)
        buf.writeNat(min)
        buf.writeNat(exp)
        buf.writeNat(compilerBytes.length)
        buf.writeBytes(compilerBytes, compilerBytes.length)
        buf.writeUncompressedLong((237478: Long))
        buf.writeUncompressedLong((324789: Long))
        buf

    case class CustomScalaConfig(compilerVersion: TastyVersion) extends TastyUnpickler.Scala3CompilerConfig:
        override def majorVersion: Int = compilerVersion.major
        override def minorVersion: Int = compilerVersion.minor
        override def experimentalVersion: Int = compilerVersion.experimental

    case class CustomGenericConfig(compilerVersion: TastyVersion) extends UnpicklerConfig.Generic:
        override def majorVersion: Int = compilerVersion.major
        override def minorVersion: Int = compilerVersion.minor
        override def experimentalVersion: Int = compilerVersion.experimental

    def runTest(file: TastyVersion, read: TastyVersion, compiler: String, generic: Boolean = False): Unit =
        headerBuffer = fillHeader(file.major, file.minor, file.experimental, compiler)
        bs = headerBuffer.bytes.clone
        config = if (generic): CustomGenericConfig(read) else: CustomScalaConfig(read)
        hr = new TastyHeaderUnpickler(config, new TastyReader(bs))
        hr.readFullHeader()

    def expectUnpickleError(op: => Unit)(message: String) =
        try:
            op
            fail()
        except UnpickleException as err: assert(err.getMessage.contains(message))
