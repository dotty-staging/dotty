# package dotty.tools
# package dotc
# package core
# package tasty
from .dotty.tools.tasty import TastyBuffer
from .TastyBuffer import *
from .collection import mutable
from .Names import Name, SimpleName, DerivedName, TypeName
from .NameKinds import *
from .NameOps import *
from scala.io import Codec
from .NameTags import SIGNED, TARGETSIGNED

open class NameBuffer extends TastyBuffer(10000):
    from .NameBuffer import *
    private val nameRefs = new mutable.LinkedHashMap[Name, NameRef]

    open def nameIndex(name: Name): NameRef =
        name1 = name.toTermName
        match nameRefs.get(name1):
        case Some(ref): ref
        case `None`:
            match name1:
            case SignedName(original, Signature(params, result), target):
                nameIndex(original)
                if not original.matchesTargetName(target): nameIndex(target)
                nameIndex(result)
                params.foreach:
                    case (param: TypeName): nameIndex(param)
                    case _: ()
            case AnyQualifiedName(prefix, name):
                nameIndex(prefix)
                nameIndex(name)
            case AnyUniqueName(original, separator, num):
                nameIndex(separator)
                if (not original.isEmpty): nameIndex(original)
            case DerivedName(original, _): nameIndex(original)
            case _: ()
            ref = NameRef(nameRefs.size)
            nameRefs(name1) := ref
            ref

    open def utf8Index(value: String): NameRef =
        from .Decorators import toTermName
        nameIndex(value.toTermName)

    private inline def withLength(inline op: Unit, lengthWidth: Int = 1): Unit =
        lengthAddr = currentAddr
        var i := 0
        while i < lengthWidth:
            writeByte(0)
            i += 1
        op
        length = currentAddr.index - lengthAddr.index - lengthWidth
        putNat(lengthAddr, length, lengthWidth)

    open def writeNameRef(ref: NameRef): Unit = writeNat(ref.index)
    open def writeNameRef(name: Name): Unit = writeNameRef(nameRefs(name.toTermName))

    open def writeParamSig(paramSig: Signature.ParamSig): Unit =
        encodedValue =
            match paramSig:
            case (paramSig: TypeName): nameRefs(paramSig.toTermName).index
            case (paramSig: Int): -paramSig

        writeInt(encodedValue)

    open def pickleNameContents(name: Name): Unit =
        tag = name.toTermName.info.kind.tag
        match name.toTermName:
        case (name: SimpleName):
            writeByte(tag)
            bytes = name.toUTF8Bytes()
            writeNat(bytes.length)
            writeBytes(bytes, bytes.length)
        case AnyQualifiedName(prefix, name):
            writeByte(tag)
            withLength:
                writeNameRef(prefix)
                writeNameRef(name)
        case AnyUniqueName(original, separator, num):
            writeByte(tag)
            withLength:
                writeNameRef(separator)
                writeNat(num)
                if (not original.isEmpty): writeNameRef(original)
        case AnyNumberedName(original, num):
            writeByte(tag)
            withLength:
                writeNameRef(original)
                writeNat(num)
        case SignedName(original, Signature(paramsSig, result), target):
            needsTarget = not original.matchesTargetName(target)
            writeByte(if needsTarget: TARGETSIGNED else: SIGNED)
            withLength(local:
                writeNameRef(original)
                if needsTarget: writeNameRef(target)
                writeNameRef(result)
                paramsSig.foreach(writeParamSig)
            , if ((paramsSig.length + 3) * maxIndexWidth <= maxNumInByte): 1 else: 2)
        case DerivedName(original, _):
            writeByte(tag)
            withLength(writeNameRef(original))

    override open def assemble(): Unit =
        var i := 0
        for (name, ref) in nameRefs:
            ref = nameRefs(name)
            assert(ref.index == i)
            i += 1
            pickleNameContents(name)

object NameBuffer:
    private val maxIndexWidth = 3  # allows name indices up to 2^21.
    private val payloadBitsPerByte = 7  # determined by nat encoding in TastyBuffer
    private val maxNumInByte = (1 << payloadBitsPerByte) - 1
