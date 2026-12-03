# package dotty.tools.dotc.semanticdb
from .dotty.tools.dotc.semanticdb.internal import *
from scala.annotation.internal import sharable
from .Signature import ClassSignature, MethodSignature, TypeSignature, ValueSignature

@SerialVersionUID((0: Long)) case class SignatureMessage(sealedValue: dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.Empty) extends SemanticdbGeneratedMessage:
    derive CanEqual
    @transient @sharable private var __serializedSizeMemoized: _root_.scala.Int := 0

    private def __computeSerializedSize(): _root_.scala.Int =
        var __size := 0
        if (sealedValue.classSignature.isDefined):
            __value = sealedValue.classSignature.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.methodSignature.isDefined):
            __value = sealedValue.methodSignature.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.typeSignature.isDefined):
            __value = sealedValue.typeSignature.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.valueSignature.isDefined):
            __value = sealedValue.valueSignature.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        __size

    override def serializedSize: _root_.scala.Int =
        var __size := __serializedSizeMemoized
        if (__size == 0):
            __size := __computeSerializedSize() + 1
            __serializedSizeMemoized := __size
        __size - 1

    def writeTo(`_output__`: SemanticdbOutputStream): _root_.scala.Unit =
        sealedValue.classSignature.foreach: __v =>
            __m = __v
            _output__.writeTag(1, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.methodSignature.foreach: __v =>
            __m = __v
            _output__.writeTag(2, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.typeSignature.foreach: __v =>
            __m = __v
            _output__.writeTag(3, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.valueSignature.foreach: __v =>
            __m = __v
            _output__.writeTag(4, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)

    def getClassSignature: dotty.tools.dotc.semanticdb.Signature.ClassSignature =
        sealedValue.classSignature.getOrElse:
            dotty.tools.dotc.semanticdb.Signature.ClassSignature.defaultInstance

    def withClassSignature(__v: dotty.tools.dotc.semanticdb.Signature.ClassSignature): SignatureMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.ClassSignature(__v))

    def getMethodSignature: dotty.tools.dotc.semanticdb.Signature.MethodSignature =
        sealedValue.methodSignature.getOrElse:
            dotty.tools.dotc.semanticdb.Signature.MethodSignature.defaultInstance

    def withMethodSignature(__v: dotty.tools.dotc.semanticdb.Signature.MethodSignature): SignatureMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.MethodSignature(__v))

    def getTypeSignature: dotty.tools.dotc.semanticdb.Signature.TypeSignature =
        sealedValue.typeSignature.getOrElse:
            dotty.tools.dotc.semanticdb.Signature.TypeSignature.defaultInstance

    def withTypeSignature(__v: dotty.tools.dotc.semanticdb.Signature.TypeSignature): SignatureMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.TypeSignature(__v))

    def getValueSignature: dotty.tools.dotc.semanticdb.Signature.ValueSignature =
        sealedValue.valueSignature.getOrElse:
            dotty.tools.dotc.semanticdb.Signature.ValueSignature.defaultInstance

    def withValueSignature(__v: dotty.tools.dotc.semanticdb.Signature.ValueSignature): SignatureMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.ValueSignature(__v))

    def clearSealedValue: SignatureMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.Empty)

    def withSealedValue(__v: dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue): SignatureMessage =
        copy(sealedValue = __v)

    def toSignature: dotty.tools.dotc.semanticdb.Signature =
        dotty.tools.dotc.semanticdb.Signature.SignatureTypeMapper.toCustom(self)
    # @@protoc_insertion_point(GeneratedMessage[dotty.tools.dotc.semanticdb.Signature])

object SignatureMessage extends SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.SignatureMessage]:
    witness def messageCompanion: SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.SignatureMessage] =
        self

    def parseFrom(`_input__`: SemanticdbInputStream): dotty.tools.dotc.semanticdb.SignatureMessage =
        var __sealedValue: dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue :=
            dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.Empty

        var _done__ := False
        while (not _done__):
            _tag__ = _input__.readTag()
            match _tag__ :
            case 0: _done__ := True
            case 10:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.ClassSignature:
                        __sealedValue.classSignature.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Signature.ClassSignature](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 18:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.MethodSignature:
                        __sealedValue.methodSignature.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Signature.MethodSignature](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 26:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.TypeSignature:
                        __sealedValue.typeSignature.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Signature.TypeSignature](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 34:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.ValueSignature:
                        __sealedValue.valueSignature.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Signature.ValueSignature](_input__)):
                            LiteParser.readMessage(_input__, _)
            case tag: _input__.skipField(tag)
        dotty.tools.dotc.semanticdb.SignatureMessage(sealedValue = __sealedValue)

    lazy val defaultInstance =
        dotty.tools.dotc.semanticdb.SignatureMessage(sealedValue = dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue.Empty)

    sealed trait SealedValue extends SemanticdbGeneratedOneof:
        derive CanEqual
        def isEmpty: _root_.scala.Boolean = False
        def isDefined: _root_.scala.Boolean = True
        def isClassSignature: _root_.scala.Boolean = False
        def isMethodSignature: _root_.scala.Boolean = False
        def isTypeSignature: _root_.scala.Boolean = False
        def isValueSignature: _root_.scala.Boolean = False

        def classSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.ClassSignature] =
            _root_.scala.`None`

        def methodSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.MethodSignature] =
            _root_.scala.`None`

        def typeSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.TypeSignature] =
            _root_.scala.`None`

        def valueSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.ValueSignature] =
            _root_.scala.`None`

    object SealedValue:
        @SerialVersionUID((0: Long)) case object Empty extends dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue:
            type ValueType = _root_.scala.Nothing
            override def isEmpty: _root_.scala.Boolean = True
            override def isDefined: _root_.scala.Boolean = False
            override def number: _root_.scala.Int = 0
            override def value: _root_.scala.Nothing = raise new java.util.NoSuchElementException("Empty.value")

        @SerialVersionUID((0: Long)) case class ClassSignature(value: dotty.tools.dotc.semanticdb.Signature.ClassSignature) extends dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Signature.ClassSignature
            override def isClassSignature: _root_.scala.Boolean = True

            override def classSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.ClassSignature] =
                Some(value)

            override def number: _root_.scala.Int = 1

        @SerialVersionUID((0: Long)) case class MethodSignature(value: dotty.tools.dotc.semanticdb.Signature.MethodSignature) extends dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Signature.MethodSignature
            override def isMethodSignature: _root_.scala.Boolean = True

            override def methodSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.MethodSignature] =
                Some(value)

            override def number: _root_.scala.Int = 2

        @SerialVersionUID((0: Long)) case class TypeSignature(value: dotty.tools.dotc.semanticdb.Signature.TypeSignature) extends dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Signature.TypeSignature
            override def isTypeSignature: _root_.scala.Boolean = True

            override def typeSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.TypeSignature] =
                Some(value)

            override def number: _root_.scala.Int = 3

        @SerialVersionUID((0: Long)) case class ValueSignature(value: dotty.tools.dotc.semanticdb.Signature.ValueSignature) extends dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Signature.ValueSignature
            override def isValueSignature: _root_.scala.Boolean = True

            override def valueSignature: _root_.scala.Option[dotty.tools.dotc.semanticdb.Signature.ValueSignature] =
                Some(value)

            override def number: _root_.scala.Int = 4

    inline val CLASS_SIGNATURE_FIELD_NUMBER = 1
    inline val METHOD_SIGNATURE_FIELD_NUMBER = 2
    inline val TYPE_SIGNATURE_FIELD_NUMBER = 3
    inline val VALUE_SIGNATURE_FIELD_NUMBER = 4

    def of(sealedValue: dotty.tools.dotc.semanticdb.SignatureMessage.SealedValue): _root_.dotty.tools.dotc.semanticdb.SignatureMessage =
        _root_.dotty.tools.dotc.semanticdb.SignatureMessage(sealedValue)
    # @@protoc_insertion_point(GeneratedMessageCompanion[dotty.tools.dotc.semanticdb.Signature])
