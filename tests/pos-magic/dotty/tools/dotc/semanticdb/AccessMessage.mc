# package dotty.tools.dotc.semanticdb
from .dotty.tools.dotc.semanticdb.internal import *
from scala.annotation.internal import sharable
from .Access import PrivateAccess, PrivateThisAccess, PrivateWithinAccess, ProtectedAccess, ProtectedThisAccess, ProtectedWithinAccess, PublicAccess

@SerialVersionUID((0: Long)) case class AccessMessage(sealedValue: dotty.tools.dotc.semanticdb.AccessMessage.SealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.Empty) extends SemanticdbGeneratedMessage:
    derive CanEqual
    @transient @sharable private var __serializedSizeMemoized: _root_.scala.Int := 0

    private def __computeSerializedSize(): _root_.scala.Int =
        var __size := 0
        if (sealedValue.privateAccess.isDefined):
            __value = sealedValue.privateAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.privateThisAccess.isDefined):
            __value = sealedValue.privateThisAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.privateWithinAccess.isDefined):
            __value = sealedValue.privateWithinAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.protectedAccess.isDefined):
            __value = sealedValue.protectedAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.protectedThisAccess.isDefined):
            __value = sealedValue.protectedThisAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.protectedWithinAccess.isDefined):
            __value = sealedValue.protectedWithinAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.publicAccess.isDefined):
            __value = sealedValue.publicAccess.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        __size

    override def serializedSize: _root_.scala.Int =
        var __size := __serializedSizeMemoized
        if (__size == 0):
            __size := __computeSerializedSize() + 1
            __serializedSizeMemoized := __size
        __size - 1

    def writeTo(`_output__`: SemanticdbOutputStream): _root_.scala.Unit =
        sealedValue.privateAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(1, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.privateThisAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(2, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.privateWithinAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(3, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.protectedAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(4, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.protectedThisAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(5, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.protectedWithinAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(6, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.publicAccess.foreach: __v =>
            __m = __v
            _output__.writeTag(7, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)

    def getPrivateAccess: dotty.tools.dotc.semanticdb.Access.PrivateAccess =
        sealedValue.privateAccess.getOrElse:
            dotty.tools.dotc.semanticdb.Access.PrivateAccess.defaultInstance

    def withPrivateAccess(__v: dotty.tools.dotc.semanticdb.Access.PrivateAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PrivateAccess(__v))

    def getPrivateThisAccess: dotty.tools.dotc.semanticdb.Access.PrivateThisAccess =
        sealedValue.privateThisAccess.getOrElse:
            dotty.tools.dotc.semanticdb.Access.PrivateThisAccess.defaultInstance

    def withPrivateThisAccess(__v: dotty.tools.dotc.semanticdb.Access.PrivateThisAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PrivateThisAccess(__v))

    def getPrivateWithinAccess: dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess =
        sealedValue.privateWithinAccess.getOrElse:
            dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess.defaultInstance

    def withPrivateWithinAccess(__v: dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PrivateWithinAccess(__v))

    def getProtectedAccess: dotty.tools.dotc.semanticdb.Access.ProtectedAccess =
        sealedValue.protectedAccess.getOrElse:
            dotty.tools.dotc.semanticdb.Access.ProtectedAccess.defaultInstance

    def withProtectedAccess(__v: dotty.tools.dotc.semanticdb.Access.ProtectedAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.ProtectedAccess(__v))

    def getProtectedThisAccess: dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess =
        sealedValue.protectedThisAccess.getOrElse:
            dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess.defaultInstance

    def withProtectedThisAccess(__v: dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.ProtectedThisAccess(__v))

    def getProtectedWithinAccess: dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess =
        sealedValue.protectedWithinAccess.getOrElse:
            dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess.defaultInstance

    def withProtectedWithinAccess(__v: dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.ProtectedWithinAccess(__v))

    def getPublicAccess: dotty.tools.dotc.semanticdb.Access.PublicAccess =
        sealedValue.publicAccess.getOrElse(dotty.tools.dotc.semanticdb.Access.PublicAccess.defaultInstance)

    def withPublicAccess(__v: dotty.tools.dotc.semanticdb.Access.PublicAccess): AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PublicAccess(__v))

    def clearSealedValue: AccessMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.Empty)

    def withSealedValue(__v: dotty.tools.dotc.semanticdb.AccessMessage.SealedValue): AccessMessage =
        copy(sealedValue = __v)

    def toAccess: dotty.tools.dotc.semanticdb.Access =
        dotty.tools.dotc.semanticdb.Access.AccessTypeMapper.toCustom(self)
    # @@protoc_insertion_point(GeneratedMessage[dotty.tools.dotc.semanticdb.Access])

object AccessMessage extends SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.AccessMessage]:
    witness def messageCompanion: SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.AccessMessage] =
        self

    def parseFrom(`_input__`: SemanticdbInputStream): dotty.tools.dotc.semanticdb.AccessMessage =
        var __sealedValue: dotty.tools.dotc.semanticdb.AccessMessage.SealedValue :=
            dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.Empty

        var _done__ := False
        while (not _done__):
            _tag__ = _input__.readTag()
            match _tag__ :
            case 0: _done__ := True
            case 10:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PrivateAccess:
                        __sealedValue.privateAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.PrivateAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 18:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PrivateThisAccess:
                        __sealedValue.privateThisAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.PrivateThisAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 26:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PrivateWithinAccess:
                        __sealedValue.privateWithinAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 34:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.ProtectedAccess:
                        __sealedValue.protectedAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.ProtectedAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 42:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.ProtectedThisAccess:
                        __sealedValue.protectedThisAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 50:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.ProtectedWithinAccess:
                        __sealedValue.protectedWithinAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 58:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.PublicAccess:
                        __sealedValue.publicAccess.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Access.PublicAccess](_input__)):
                            LiteParser.readMessage(_input__, _)
            case tag: _input__.skipField(tag)
        dotty.tools.dotc.semanticdb.AccessMessage(sealedValue = __sealedValue)

    lazy val defaultInstance =
        dotty.tools.dotc.semanticdb.AccessMessage(sealedValue = dotty.tools.dotc.semanticdb.AccessMessage.SealedValue.Empty)

    sealed trait SealedValue extends SemanticdbGeneratedOneof:
        derive CanEqual
        def isEmpty: _root_.scala.Boolean = False
        def isDefined: _root_.scala.Boolean = True
        def isPrivateAccess: _root_.scala.Boolean = False
        def isPrivateThisAccess: _root_.scala.Boolean = False
        def isPrivateWithinAccess: _root_.scala.Boolean = False
        def isProtectedAccess: _root_.scala.Boolean = False
        def isProtectedThisAccess: _root_.scala.Boolean = False
        def isProtectedWithinAccess: _root_.scala.Boolean = False
        def isPublicAccess: _root_.scala.Boolean = False

        def privateAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PrivateAccess] =
            _root_.scala.`None`

        def privateThisAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PrivateThisAccess] =
            _root_.scala.`None`

        def privateWithinAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess] =
            _root_.scala.`None`

        def protectedAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.ProtectedAccess] =
            _root_.scala.`None`

        def protectedThisAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess] =
            _root_.scala.`None`

        def protectedWithinAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess] =
            _root_.scala.`None`

        def publicAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PublicAccess] =
            _root_.scala.`None`

    object SealedValue:
        @SerialVersionUID((0: Long)) case object Empty extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            type ValueType = _root_.scala.Nothing
            override def isEmpty: _root_.scala.Boolean = True
            override def isDefined: _root_.scala.Boolean = False
            override def number: _root_.scala.Int = 0
            override def value: _root_.scala.Nothing = raise new java.util.NoSuchElementException("Empty.value")

        @SerialVersionUID((0: Long)) case class PrivateAccess(value: dotty.tools.dotc.semanticdb.Access.PrivateAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.PrivateAccess
            override def isPrivateAccess: _root_.scala.Boolean = True

            override def privateAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PrivateAccess] =
                Some(value)

            override def number: _root_.scala.Int = 1

        @SerialVersionUID((0: Long)) case class PrivateThisAccess(value: dotty.tools.dotc.semanticdb.Access.PrivateThisAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.PrivateThisAccess
            override def isPrivateThisAccess: _root_.scala.Boolean = True

            override def privateThisAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PrivateThisAccess] =
                Some(value)

            override def number: _root_.scala.Int = 2

        @SerialVersionUID((0: Long)) case class PrivateWithinAccess(value: dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess
            override def isPrivateWithinAccess: _root_.scala.Boolean = True

            override def privateWithinAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PrivateWithinAccess] =
                Some(value)

            override def number: _root_.scala.Int = 3

        @SerialVersionUID((0: Long)) case class ProtectedAccess(value: dotty.tools.dotc.semanticdb.Access.ProtectedAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.ProtectedAccess
            override def isProtectedAccess: _root_.scala.Boolean = True

            override def protectedAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.ProtectedAccess] =
                Some(value)

            override def number: _root_.scala.Int = 4

        @SerialVersionUID((0: Long)) case class ProtectedThisAccess(value: dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess
            override def isProtectedThisAccess: _root_.scala.Boolean = True

            override def protectedThisAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.ProtectedThisAccess] =
                Some(value)

            override def number: _root_.scala.Int = 5

        @SerialVersionUID((0: Long)) case class ProtectedWithinAccess(value: dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess
            override def isProtectedWithinAccess: _root_.scala.Boolean = True

            override def protectedWithinAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.ProtectedWithinAccess] =
                Some(value)

            override def number: _root_.scala.Int = 6

        @SerialVersionUID((0: Long)) case class PublicAccess(value: dotty.tools.dotc.semanticdb.Access.PublicAccess) extends dotty.tools.dotc.semanticdb.AccessMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Access.PublicAccess
            override def isPublicAccess: _root_.scala.Boolean = True

            override def publicAccess: _root_.scala.Option[dotty.tools.dotc.semanticdb.Access.PublicAccess] =
                Some(value)

            override def number: _root_.scala.Int = 7

    inline val PRIVATE_ACCESS_FIELD_NUMBER = 1
    inline val PRIVATE_THIS_ACCESS_FIELD_NUMBER = 2
    inline val PRIVATE_WITHIN_ACCESS_FIELD_NUMBER = 3
    inline val PROTECTED_ACCESS_FIELD_NUMBER = 4
    inline val PROTECTED_THIS_ACCESS_FIELD_NUMBER = 5
    inline val PROTECTED_WITHIN_ACCESS_FIELD_NUMBER = 6
    inline val PUBLIC_ACCESS_FIELD_NUMBER = 7

    def of(sealedValue: dotty.tools.dotc.semanticdb.AccessMessage.SealedValue): _root_.dotty.tools.dotc.semanticdb.AccessMessage =
        _root_.dotty.tools.dotc.semanticdb.AccessMessage(sealedValue)
    # @@protoc_insertion_point(GeneratedMessageCompanion[dotty.tools.dotc.semanticdb.Access])
