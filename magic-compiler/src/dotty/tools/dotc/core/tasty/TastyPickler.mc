# package dotty.tools
# package dotc
# package core
# package tasty
from .dotty.tools.tasty import TastyBuffer, TastyFormat, TastyHash
from .dotty.tools.tasty.besteffort import BestEffortTastyFormat
from .TastyFormat import *
from .TastyBuffer import *
from .collection import mutable
from .core.Symbols import ClassSymbol
from .Decorators import *

object TastyPickler:
    private val versionString = s"Scala {config.Properties.simpleVersionString}"

open class TastyPickler(open val rootCls: ClassSymbol, isBestEffortTasty: Boolean):
    private val sections = new mutable.ArrayBuffer[(NameRef, TastyBuffer)]
    open val nameBuffer: NameBuffer = new NameBuffer

    open def newSection(name: String, buf: TastyBuffer): Unit =
        sections += (nameBuffer.nameIndex(name.toTermName), buf)

    open def assembleParts(): Array[Byte] =
        def lengthWithLength(buf: TastyBuffer) = buf.length + natSize(buf.length)
        nameBuffer.assemble()
        sections.foreach(_._2.assemble())
        nameBufferHash = TastyHash.pjwHash64(nameBuffer.bytes, nameBuffer.length)
        val treeSectionHash +: otherSectionHashes =
            (sections.map(x => TastyHash.pjwHash64(x._2.bytes, x._2.length)): @unchecked)
        # Hash of name table and tree
        val uuidLow: Long = nameBufferHash ^ treeSectionHash
        # Hash of positions, comments and any additional section
        val uuidHi: Long = otherSectionHashes.fold((0: Long))(_ ^ _)

        headerBuffer =
            fileHeader = if isBestEffortTasty: BestEffortTastyFormat.bestEffortHeader else: header
            buf = new TastyBuffer(fileHeader.length + TastyPickler.versionString.length + 32)
            for ch in fileHeader: buf.writeByte(ch.toByte)
            buf.writeNat(MajorVersion)
            buf.writeNat(MinorVersion)
            if isBestEffortTasty: buf.writeNat(BestEffortTastyFormat.PatchVersion)
            buf.writeNat(ExperimentalVersion)
            buf.writeUtf8(TastyPickler.versionString)
            buf.writeUncompressedLong(uuidLow)
            buf.writeUncompressedLong(uuidHi)
            buf

        totalSize =
            headerBuffer.length + lengthWithLength(nameBuffer) + [natSize(nameRef.index) + lengthWithLength(buf) for (nameRef, buf) in sections].sum

        all = new TastyBuffer(totalSize)
        all.writeBytes(headerBuffer.bytes, headerBuffer.length)
        all.writeNat(nameBuffer.length)
        all.writeBytes(nameBuffer.bytes, nameBuffer.length)
        for (nameRef, buf) in sections:
            all.writeNat(nameRef.index)
            all.writeNat(buf.length)
            all.writeBytes(buf.bytes, buf.length)
        assert(
            all.length == totalSize and all.bytes.length == totalSize,
            s"totalSize = {totalSize}, all.length = {all.length}, all.bytes.length = {all.bytes.length}"
        )
        all.bytes
