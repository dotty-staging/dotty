# package dotty.tools.dotc.semanticdb
from .dotty.tools.dotc.semanticdb.internal import *
from scala.annotation.internal import sharable
from .Constant import BooleanConstant, ByteConstant, CharConstant, DoubleConstant, FloatConstant, IntConstant, LongConstant, NullConstant, ShortConstant, StringConstant, UnitConstant

@SerialVersionUID((0: Long)) case class ConstantMessage(sealedValue: dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.Empty) extends SemanticdbGeneratedMessage:
    derive CanEqual
    @transient @sharable private var __serializedSizeMemoized: _root_.scala.Int := 0

    private def __computeSerializedSize(): _root_.scala.Int =
        var __size := 0
        if (sealedValue.unitConstant.isDefined):
            __value = sealedValue.unitConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.booleanConstant.isDefined):
            __value = sealedValue.booleanConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.byteConstant.isDefined):
            __value = sealedValue.byteConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.shortConstant.isDefined):
            __value = sealedValue.shortConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.charConstant.isDefined):
            __value = sealedValue.charConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.intConstant.isDefined):
            __value = sealedValue.intConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.longConstant.isDefined):
            __value = sealedValue.longConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.floatConstant.isDefined):
            __value = sealedValue.floatConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.doubleConstant.isDefined):
            __value = sealedValue.doubleConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.stringConstant.isDefined):
            __value = sealedValue.stringConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.nullConstant.isDefined):
            __value = sealedValue.nullConstant.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        __size

    override def serializedSize: _root_.scala.Int =
        var __size := __serializedSizeMemoized
        if (__size == 0):
            __size := __computeSerializedSize() + 1
            __serializedSizeMemoized := __size
        __size - 1

    def writeTo(`_output__`: SemanticdbOutputStream): _root_.scala.Unit =
        sealedValue.unitConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(1, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.booleanConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(2, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.byteConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(3, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.shortConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(4, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.charConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(5, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.intConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(6, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.longConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(7, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.floatConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(8, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.doubleConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(9, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.stringConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(10, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.nullConstant.foreach: __v =>
            __m = __v
            _output__.writeTag(11, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)

    def getUnitConstant: dotty.tools.dotc.semanticdb.Constant.UnitConstant =
        sealedValue.unitConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.UnitConstant.defaultInstance

    def withUnitConstant(__v: dotty.tools.dotc.semanticdb.Constant.UnitConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.UnitConstant(__v))

    def getBooleanConstant: dotty.tools.dotc.semanticdb.Constant.BooleanConstant =
        sealedValue.booleanConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.BooleanConstant.defaultInstance

    def withBooleanConstant(__v: dotty.tools.dotc.semanticdb.Constant.BooleanConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.BooleanConstant(__v))

    def getByteConstant: dotty.tools.dotc.semanticdb.Constant.ByteConstant =
        sealedValue.byteConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.ByteConstant.defaultInstance

    def withByteConstant(__v: dotty.tools.dotc.semanticdb.Constant.ByteConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.ByteConstant(__v))

    def getShortConstant: dotty.tools.dotc.semanticdb.Constant.ShortConstant =
        sealedValue.shortConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.ShortConstant.defaultInstance

    def withShortConstant(__v: dotty.tools.dotc.semanticdb.Constant.ShortConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.ShortConstant(__v))

    def getCharConstant: dotty.tools.dotc.semanticdb.Constant.CharConstant =
        sealedValue.charConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.CharConstant.defaultInstance

    def withCharConstant(__v: dotty.tools.dotc.semanticdb.Constant.CharConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.CharConstant(__v))

    def getIntConstant: dotty.tools.dotc.semanticdb.Constant.IntConstant =
        sealedValue.intConstant.getOrElse(dotty.tools.dotc.semanticdb.Constant.IntConstant.defaultInstance)

    def withIntConstant(__v: dotty.tools.dotc.semanticdb.Constant.IntConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.IntConstant(__v))

    def getLongConstant: dotty.tools.dotc.semanticdb.Constant.LongConstant =
        sealedValue.longConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.LongConstant.defaultInstance

    def withLongConstant(__v: dotty.tools.dotc.semanticdb.Constant.LongConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.LongConstant(__v))

    def getFloatConstant: dotty.tools.dotc.semanticdb.Constant.FloatConstant =
        sealedValue.floatConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.FloatConstant.defaultInstance

    def withFloatConstant(__v: dotty.tools.dotc.semanticdb.Constant.FloatConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.FloatConstant(__v))

    def getDoubleConstant: dotty.tools.dotc.semanticdb.Constant.DoubleConstant =
        sealedValue.doubleConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.DoubleConstant.defaultInstance

    def withDoubleConstant(__v: dotty.tools.dotc.semanticdb.Constant.DoubleConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.DoubleConstant(__v))

    def getStringConstant: dotty.tools.dotc.semanticdb.Constant.StringConstant =
        sealedValue.stringConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.StringConstant.defaultInstance

    def withStringConstant(__v: dotty.tools.dotc.semanticdb.Constant.StringConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.StringConstant(__v))

    def getNullConstant: dotty.tools.dotc.semanticdb.Constant.NullConstant =
        sealedValue.nullConstant.getOrElse:
            dotty.tools.dotc.semanticdb.Constant.NullConstant.defaultInstance

    def withNullConstant(__v: dotty.tools.dotc.semanticdb.Constant.NullConstant): ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.NullConstant(__v))

    def clearSealedValue: ConstantMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.Empty)

    def withSealedValue(__v: dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue): ConstantMessage =
        copy(sealedValue = __v)

    def toConstant: dotty.tools.dotc.semanticdb.Constant =
        dotty.tools.dotc.semanticdb.Constant.ConstantTypeMapper.toCustom(self)
    # @@protoc_insertion_point(GeneratedMessage[dotty.tools.dotc.semanticdb.Constant])

object ConstantMessage extends SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.ConstantMessage]:
    witness def messageCompanion: SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.ConstantMessage] =
        self

    def parseFrom(`_input__`: SemanticdbInputStream): dotty.tools.dotc.semanticdb.ConstantMessage =
        var __sealedValue: dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue :=
            dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.Empty

        var _done__ := False
        while (not _done__):
            _tag__ = _input__.readTag()
            match _tag__ :
            case 0: _done__ := True
            case 10:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.UnitConstant:
                        __sealedValue.unitConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.UnitConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 18:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.BooleanConstant:
                        __sealedValue.booleanConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.BooleanConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 26:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.ByteConstant:
                        __sealedValue.byteConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.ByteConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 34:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.ShortConstant:
                        __sealedValue.shortConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.ShortConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 42:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.CharConstant:
                        __sealedValue.charConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.CharConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 50:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.IntConstant:
                        __sealedValue.intConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.IntConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 58:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.LongConstant:
                        __sealedValue.longConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.LongConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 66:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.FloatConstant:
                        __sealedValue.floatConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.FloatConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 74:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.DoubleConstant:
                        __sealedValue.doubleConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.DoubleConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 82:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.StringConstant:
                        __sealedValue.stringConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.StringConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 90:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.NullConstant:
                        __sealedValue.nullConstant.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Constant.NullConstant](_input__)):
                            LiteParser.readMessage(_input__, _)
            case tag: _input__.skipField(tag)
        dotty.tools.dotc.semanticdb.ConstantMessage(sealedValue = __sealedValue)

    lazy val defaultInstance =
        dotty.tools.dotc.semanticdb.ConstantMessage(sealedValue = dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue.Empty)

    sealed trait SealedValue extends SemanticdbGeneratedOneof:
        derive CanEqual
        def isEmpty: _root_.scala.Boolean = False
        def isDefined: _root_.scala.Boolean = True
        def isUnitConstant: _root_.scala.Boolean = False
        def isBooleanConstant: _root_.scala.Boolean = False
        def isByteConstant: _root_.scala.Boolean = False
        def isShortConstant: _root_.scala.Boolean = False
        def isCharConstant: _root_.scala.Boolean = False
        def isIntConstant: _root_.scala.Boolean = False
        def isLongConstant: _root_.scala.Boolean = False
        def isFloatConstant: _root_.scala.Boolean = False
        def isDoubleConstant: _root_.scala.Boolean = False
        def isStringConstant: _root_.scala.Boolean = False
        def isNullConstant: _root_.scala.Boolean = False

        def unitConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.UnitConstant] =
            _root_.scala.`None`

        def booleanConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.BooleanConstant] =
            _root_.scala.`None`

        def byteConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.ByteConstant] =
            _root_.scala.`None`

        def shortConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.ShortConstant] =
            _root_.scala.`None`

        def charConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.CharConstant] =
            _root_.scala.`None`

        def intConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.IntConstant] =
            _root_.scala.`None`

        def longConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.LongConstant] =
            _root_.scala.`None`

        def floatConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.FloatConstant] =
            _root_.scala.`None`

        def doubleConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.DoubleConstant] =
            _root_.scala.`None`

        def stringConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.StringConstant] =
            _root_.scala.`None`

        def nullConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.NullConstant] =
            _root_.scala.`None`

    object SealedValue:
        @SerialVersionUID((0: Long)) case object Empty extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            type ValueType = _root_.scala.Nothing
            override def isEmpty: _root_.scala.Boolean = True
            override def isDefined: _root_.scala.Boolean = False
            override def number: _root_.scala.Int = 0
            override def value: _root_.scala.Nothing = raise new java.util.NoSuchElementException("Empty.value")

        @SerialVersionUID((0: Long)) case class UnitConstant(value: dotty.tools.dotc.semanticdb.Constant.UnitConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.UnitConstant
            override def isUnitConstant: _root_.scala.Boolean = True

            override def unitConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.UnitConstant] =
                Some(value)

            override def number: _root_.scala.Int = 1

        @SerialVersionUID((0: Long)) case class BooleanConstant(value: dotty.tools.dotc.semanticdb.Constant.BooleanConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.BooleanConstant
            override def isBooleanConstant: _root_.scala.Boolean = True

            override def booleanConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.BooleanConstant] =
                Some(value)

            override def number: _root_.scala.Int = 2

        @SerialVersionUID((0: Long)) case class ByteConstant(value: dotty.tools.dotc.semanticdb.Constant.ByteConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.ByteConstant
            override def isByteConstant: _root_.scala.Boolean = True

            override def byteConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.ByteConstant] =
                Some(value)

            override def number: _root_.scala.Int = 3

        @SerialVersionUID((0: Long)) case class ShortConstant(value: dotty.tools.dotc.semanticdb.Constant.ShortConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.ShortConstant
            override def isShortConstant: _root_.scala.Boolean = True

            override def shortConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.ShortConstant] =
                Some(value)

            override def number: _root_.scala.Int = 4

        @SerialVersionUID((0: Long)) case class CharConstant(value: dotty.tools.dotc.semanticdb.Constant.CharConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.CharConstant
            override def isCharConstant: _root_.scala.Boolean = True

            override def charConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.CharConstant] =
                Some(value)

            override def number: _root_.scala.Int = 5

        @SerialVersionUID((0: Long)) case class IntConstant(value: dotty.tools.dotc.semanticdb.Constant.IntConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.IntConstant
            override def isIntConstant: _root_.scala.Boolean = True

            override def intConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.IntConstant] =
                Some(value)

            override def number: _root_.scala.Int = 6

        @SerialVersionUID((0: Long)) case class LongConstant(value: dotty.tools.dotc.semanticdb.Constant.LongConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.LongConstant
            override def isLongConstant: _root_.scala.Boolean = True

            override def longConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.LongConstant] =
                Some(value)

            override def number: _root_.scala.Int = 7

        @SerialVersionUID((0: Long)) case class FloatConstant(value: dotty.tools.dotc.semanticdb.Constant.FloatConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.FloatConstant
            override def isFloatConstant: _root_.scala.Boolean = True

            override def floatConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.FloatConstant] =
                Some(value)

            override def number: _root_.scala.Int = 8

        @SerialVersionUID((0: Long)) case class DoubleConstant(value: dotty.tools.dotc.semanticdb.Constant.DoubleConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.DoubleConstant
            override def isDoubleConstant: _root_.scala.Boolean = True

            override def doubleConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.DoubleConstant] =
                Some(value)

            override def number: _root_.scala.Int = 9

        @SerialVersionUID((0: Long)) case class StringConstant(value: dotty.tools.dotc.semanticdb.Constant.StringConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.StringConstant
            override def isStringConstant: _root_.scala.Boolean = True

            override def stringConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.StringConstant] =
                Some(value)

            override def number: _root_.scala.Int = 10

        @SerialVersionUID((0: Long)) case class NullConstant(value: dotty.tools.dotc.semanticdb.Constant.NullConstant) extends dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Constant.NullConstant
            override def isNullConstant: _root_.scala.Boolean = True

            override def nullConstant: _root_.scala.Option[dotty.tools.dotc.semanticdb.Constant.NullConstant] =
                Some(value)

            override def number: _root_.scala.Int = 11

    inline val UNIT_CONSTANT_FIELD_NUMBER = 1
    inline val BOOLEAN_CONSTANT_FIELD_NUMBER = 2
    inline val BYTE_CONSTANT_FIELD_NUMBER = 3
    inline val SHORT_CONSTANT_FIELD_NUMBER = 4
    inline val CHAR_CONSTANT_FIELD_NUMBER = 5
    inline val INT_CONSTANT_FIELD_NUMBER = 6
    inline val LONG_CONSTANT_FIELD_NUMBER = 7
    inline val FLOAT_CONSTANT_FIELD_NUMBER = 8
    inline val DOUBLE_CONSTANT_FIELD_NUMBER = 9
    inline val STRING_CONSTANT_FIELD_NUMBER = 10
    inline val NULL_CONSTANT_FIELD_NUMBER = 11

    def of(sealedValue: dotty.tools.dotc.semanticdb.ConstantMessage.SealedValue): _root_.dotty.tools.dotc.semanticdb.ConstantMessage =
        _root_.dotty.tools.dotc.semanticdb.ConstantMessage(sealedValue)
    # @@protoc_insertion_point(GeneratedMessageCompanion[dotty.tools.dotc.semanticdb.Constant])
