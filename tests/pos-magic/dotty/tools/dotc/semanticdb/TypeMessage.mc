# package dotty.tools.dotc.semanticdb
from .dotty.tools.dotc.semanticdb.internal import *
from scala.annotation.internal import sharable
from .Type import AnnotatedType, ByNameType, ConstantType, ExistentialType, IntersectionType, LambdaType, MatchType, RepeatedType, SingleType, StructuralType, SuperType, ThisType, TypeRef, UnionType, UniversalType, WithType

@SerialVersionUID((0: Long)) case class TypeMessage(sealedValue: dotty.tools.dotc.semanticdb.TypeMessage.SealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.Empty) extends SemanticdbGeneratedMessage:
    derive CanEqual
    @transient @sharable private var __serializedSizeMemoized: _root_.scala.Int := 0

    private def __computeSerializedSize(): _root_.scala.Int =
        var __size := 0
        if (sealedValue.typeRef.isDefined):
            __value = sealedValue.typeRef.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.singleType.isDefined):
            __value = sealedValue.singleType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.thisType.isDefined):
            __value = sealedValue.thisType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.superType.isDefined):
            __value = sealedValue.superType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.constantType.isDefined):
            __value = sealedValue.constantType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.intersectionType.isDefined):
            __value = sealedValue.intersectionType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.unionType.isDefined):
            __value = sealedValue.unionType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.withType.isDefined):
            __value = sealedValue.withType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.structuralType.isDefined):
            __value = sealedValue.structuralType.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.annotatedType.isDefined):
            __value = sealedValue.annotatedType.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.existentialType.isDefined):
            __value = sealedValue.existentialType.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.universalType.isDefined):
            __value = sealedValue.universalType.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.byNameType.isDefined):
            __value = sealedValue.byNameType.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.repeatedType.isDefined):
            __value = sealedValue.repeatedType.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.matchType.isDefined):
            __value = sealedValue.matchType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.lambdaType.isDefined):
            __value = sealedValue.lambdaType.get
            __size += 2 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        __size

    override def serializedSize: _root_.scala.Int =
        var __size := __serializedSizeMemoized
        if (__size == 0):
            __size := __computeSerializedSize() + 1
            __serializedSizeMemoized := __size
        __size - 1

    def writeTo(`_output__`: SemanticdbOutputStream): _root_.scala.Unit =
        sealedValue.typeRef.foreach: __v =>
            __m = __v
            _output__.writeTag(2, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.structuralType.foreach: __v =>
            __m = __v
            _output__.writeTag(7, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.annotatedType.foreach: __v =>
            __m = __v
            _output__.writeTag(8, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.existentialType.foreach: __v =>
            __m = __v
            _output__.writeTag(9, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.universalType.foreach: __v =>
            __m = __v
            _output__.writeTag(10, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.byNameType.foreach: __v =>
            __m = __v
            _output__.writeTag(13, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.repeatedType.foreach: __v =>
            __m = __v
            _output__.writeTag(14, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.intersectionType.foreach: __v =>
            __m = __v
            _output__.writeTag(17, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.unionType.foreach: __v =>
            __m = __v
            _output__.writeTag(18, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.withType.foreach: __v =>
            __m = __v
            _output__.writeTag(19, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.singleType.foreach: __v =>
            __m = __v
            _output__.writeTag(20, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.thisType.foreach: __v =>
            __m = __v
            _output__.writeTag(21, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.superType.foreach: __v =>
            __m = __v
            _output__.writeTag(22, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.constantType.foreach: __v =>
            __m = __v
            _output__.writeTag(23, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.matchType.foreach: __v =>
            __m = __v
            _output__.writeTag(25, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.lambdaType.foreach: __v =>
            __m = __v
            _output__.writeTag(26, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)

    def getTypeRef: dotty.tools.dotc.semanticdb.Type.TypeRef =
        sealedValue.typeRef.getOrElse(dotty.tools.dotc.semanticdb.Type.TypeRef.defaultInstance)

    def withTypeRef(__v: dotty.tools.dotc.semanticdb.Type.TypeRef): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.TypeRef(__v))

    def getSingleType: dotty.tools.dotc.semanticdb.Type.SingleType =
        sealedValue.singleType.getOrElse(dotty.tools.dotc.semanticdb.Type.SingleType.defaultInstance)

    def withSingleType(__v: dotty.tools.dotc.semanticdb.Type.SingleType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.SingleType(__v))

    def getThisType: dotty.tools.dotc.semanticdb.Type.ThisType =
        sealedValue.thisType.getOrElse(dotty.tools.dotc.semanticdb.Type.ThisType.defaultInstance)

    def withThisType(__v: dotty.tools.dotc.semanticdb.Type.ThisType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ThisType(__v))

    def getSuperType: dotty.tools.dotc.semanticdb.Type.SuperType =
        sealedValue.superType.getOrElse(dotty.tools.dotc.semanticdb.Type.SuperType.defaultInstance)

    def withSuperType(__v: dotty.tools.dotc.semanticdb.Type.SuperType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.SuperType(__v))

    def getConstantType: dotty.tools.dotc.semanticdb.Type.ConstantType =
        sealedValue.constantType.getOrElse(dotty.tools.dotc.semanticdb.Type.ConstantType.defaultInstance)

    def withConstantType(__v: dotty.tools.dotc.semanticdb.Type.ConstantType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ConstantType(__v))

    def getIntersectionType: dotty.tools.dotc.semanticdb.Type.IntersectionType =
        sealedValue.intersectionType.getOrElse:
            dotty.tools.dotc.semanticdb.Type.IntersectionType.defaultInstance

    def withIntersectionType(__v: dotty.tools.dotc.semanticdb.Type.IntersectionType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.IntersectionType(__v))

    def getUnionType: dotty.tools.dotc.semanticdb.Type.UnionType =
        sealedValue.unionType.getOrElse(dotty.tools.dotc.semanticdb.Type.UnionType.defaultInstance)

    def withUnionType(__v: dotty.tools.dotc.semanticdb.Type.UnionType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.UnionType(__v))

    def getWithType: dotty.tools.dotc.semanticdb.Type.WithType =
        sealedValue.withType.getOrElse(dotty.tools.dotc.semanticdb.Type.WithType.defaultInstance)

    def withWithType(__v: dotty.tools.dotc.semanticdb.Type.WithType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.WithType(__v))

    def getStructuralType: dotty.tools.dotc.semanticdb.Type.StructuralType =
        sealedValue.structuralType.getOrElse:
            dotty.tools.dotc.semanticdb.Type.StructuralType.defaultInstance

    def withStructuralType(__v: dotty.tools.dotc.semanticdb.Type.StructuralType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.StructuralType(__v))

    def getAnnotatedType: dotty.tools.dotc.semanticdb.Type.AnnotatedType =
        sealedValue.annotatedType.getOrElse(dotty.tools.dotc.semanticdb.Type.AnnotatedType.defaultInstance)

    def withAnnotatedType(__v: dotty.tools.dotc.semanticdb.Type.AnnotatedType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.AnnotatedType(__v))

    def getExistentialType: dotty.tools.dotc.semanticdb.Type.ExistentialType =
        sealedValue.existentialType.getOrElse:
            dotty.tools.dotc.semanticdb.Type.ExistentialType.defaultInstance

    def withExistentialType(__v: dotty.tools.dotc.semanticdb.Type.ExistentialType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ExistentialType(__v))

    def getUniversalType: dotty.tools.dotc.semanticdb.Type.UniversalType =
        sealedValue.universalType.getOrElse(dotty.tools.dotc.semanticdb.Type.UniversalType.defaultInstance)

    def withUniversalType(__v: dotty.tools.dotc.semanticdb.Type.UniversalType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.UniversalType(__v))

    def getByNameType: dotty.tools.dotc.semanticdb.Type.ByNameType =
        sealedValue.byNameType.getOrElse(dotty.tools.dotc.semanticdb.Type.ByNameType.defaultInstance)

    def withByNameType(__v: dotty.tools.dotc.semanticdb.Type.ByNameType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ByNameType(__v))

    def getRepeatedType: dotty.tools.dotc.semanticdb.Type.RepeatedType =
        sealedValue.repeatedType.getOrElse(dotty.tools.dotc.semanticdb.Type.RepeatedType.defaultInstance)

    def withRepeatedType(__v: dotty.tools.dotc.semanticdb.Type.RepeatedType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.RepeatedType(__v))

    def getMatchType: dotty.tools.dotc.semanticdb.Type.MatchType =
        sealedValue.matchType.getOrElse(dotty.tools.dotc.semanticdb.Type.MatchType.defaultInstance)

    def withMatchType(__v: dotty.tools.dotc.semanticdb.Type.MatchType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.MatchType(__v))

    def getLambdaType: dotty.tools.dotc.semanticdb.Type.LambdaType =
        sealedValue.lambdaType.getOrElse(dotty.tools.dotc.semanticdb.Type.LambdaType.defaultInstance)

    def withLambdaType(__v: dotty.tools.dotc.semanticdb.Type.LambdaType): TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.LambdaType(__v))

    def clearSealedValue: TypeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.Empty)

    def withSealedValue(__v: dotty.tools.dotc.semanticdb.TypeMessage.SealedValue): TypeMessage =
        copy(sealedValue = __v)

    def toType: dotty.tools.dotc.semanticdb.Type =
        dotty.tools.dotc.semanticdb.Type.TypeTypeMapper.toCustom(self)
    # @@protoc_insertion_point(GeneratedMessage[dotty.tools.dotc.semanticdb.Type])

object TypeMessage extends SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.TypeMessage]:
    witness def messageCompanion: SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.TypeMessage] =
        self

    def parseFrom(`_input__`: SemanticdbInputStream): dotty.tools.dotc.semanticdb.TypeMessage =
        var __sealedValue: dotty.tools.dotc.semanticdb.TypeMessage.SealedValue :=
            dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.Empty

        var _done__ := False
        while (not _done__):
            _tag__ = _input__.readTag()
            match _tag__ :
            case 0: _done__ := True
            case 18:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.TypeRef:
                        __sealedValue.typeRef.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.TypeRef](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 162:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.SingleType:
                        __sealedValue.singleType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.SingleType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 170:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ThisType:
                        __sealedValue.thisType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.ThisType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 178:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.SuperType:
                        __sealedValue.superType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.SuperType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 186:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ConstantType:
                        __sealedValue.constantType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.ConstantType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 138:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.IntersectionType:
                        __sealedValue.intersectionType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.IntersectionType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 146:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.UnionType:
                        __sealedValue.unionType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.UnionType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 154:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.WithType:
                        __sealedValue.withType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.WithType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 58:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.StructuralType:
                        __sealedValue.structuralType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.StructuralType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 66:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.AnnotatedType:
                        __sealedValue.annotatedType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.AnnotatedType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 74:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ExistentialType:
                        __sealedValue.existentialType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.ExistentialType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 82:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.UniversalType:
                        __sealedValue.universalType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.UniversalType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 106:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.ByNameType:
                        __sealedValue.byNameType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.ByNameType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 114:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.RepeatedType:
                        __sealedValue.repeatedType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.RepeatedType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 202:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.MatchType:
                        __sealedValue.matchType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.MatchType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 210:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.LambdaType:
                        __sealedValue.lambdaType.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Type.LambdaType](_input__)):
                            LiteParser.readMessage(_input__, _)
            case tag: _input__.skipField(tag)
        dotty.tools.dotc.semanticdb.TypeMessage(sealedValue = __sealedValue)

    lazy val defaultInstance =
        dotty.tools.dotc.semanticdb.TypeMessage(sealedValue = dotty.tools.dotc.semanticdb.TypeMessage.SealedValue.Empty)

    sealed trait SealedValue extends SemanticdbGeneratedOneof:
        derive CanEqual
        def isEmpty: _root_.scala.Boolean = False
        def isDefined: _root_.scala.Boolean = True
        def isTypeRef: _root_.scala.Boolean = False
        def isSingleType: _root_.scala.Boolean = False
        def isThisType: _root_.scala.Boolean = False
        def isSuperType: _root_.scala.Boolean = False
        def isConstantType: _root_.scala.Boolean = False
        def isIntersectionType: _root_.scala.Boolean = False
        def isUnionType: _root_.scala.Boolean = False
        def isWithType: _root_.scala.Boolean = False
        def isStructuralType: _root_.scala.Boolean = False
        def isAnnotatedType: _root_.scala.Boolean = False
        def isExistentialType: _root_.scala.Boolean = False
        def isUniversalType: _root_.scala.Boolean = False
        def isByNameType: _root_.scala.Boolean = False
        def isRepeatedType: _root_.scala.Boolean = False
        def isMatchType: _root_.scala.Boolean = False
        def isLambdaType: _root_.scala.Boolean = False
        def typeRef: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.TypeRef] = _root_.scala.`None`

        def singleType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.SingleType] =
            _root_.scala.`None`

        def thisType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ThisType] = _root_.scala.`None`
        def superType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.SuperType] = _root_.scala.`None`

        def constantType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ConstantType] =
            _root_.scala.`None`

        def intersectionType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.IntersectionType] =
            _root_.scala.`None`

        def unionType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.UnionType] = _root_.scala.`None`
        def withType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.WithType] = _root_.scala.`None`

        def structuralType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.StructuralType] =
            _root_.scala.`None`

        def annotatedType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.AnnotatedType] =
            _root_.scala.`None`

        def existentialType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ExistentialType] =
            _root_.scala.`None`

        def universalType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.UniversalType] =
            _root_.scala.`None`

        def byNameType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ByNameType] =
            _root_.scala.`None`

        def repeatedType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.RepeatedType] =
            _root_.scala.`None`

        def matchType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.MatchType] = _root_.scala.`None`

        def lambdaType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.LambdaType] =
            _root_.scala.`None`

    object SealedValue:
        @SerialVersionUID((0: Long)) case object Empty extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            type ValueType = _root_.scala.Nothing
            override def isEmpty: _root_.scala.Boolean = True
            override def isDefined: _root_.scala.Boolean = False
            override def number: _root_.scala.Int = 0
            override def value: _root_.scala.Nothing = raise new java.util.NoSuchElementException("Empty.value")

        @SerialVersionUID((0: Long)) case class TypeRef(value: dotty.tools.dotc.semanticdb.Type.TypeRef) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.TypeRef
            override def isTypeRef: _root_.scala.Boolean = True
            override def typeRef: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.TypeRef] = Some(value)
            override def number: _root_.scala.Int = 2

        @SerialVersionUID((0: Long)) case class SingleType(value: dotty.tools.dotc.semanticdb.Type.SingleType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.SingleType
            override def isSingleType: _root_.scala.Boolean = True

            override def singleType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.SingleType] =
                Some(value)

            override def number: _root_.scala.Int = 20

        @SerialVersionUID((0: Long)) case class ThisType(value: dotty.tools.dotc.semanticdb.Type.ThisType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.ThisType
            override def isThisType: _root_.scala.Boolean = True
            override def thisType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ThisType] = Some(value)
            override def number: _root_.scala.Int = 21

        @SerialVersionUID((0: Long)) case class SuperType(value: dotty.tools.dotc.semanticdb.Type.SuperType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.SuperType
            override def isSuperType: _root_.scala.Boolean = True

            override def superType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.SuperType] =
                Some(value)

            override def number: _root_.scala.Int = 22

        @SerialVersionUID((0: Long)) case class ConstantType(value: dotty.tools.dotc.semanticdb.Type.ConstantType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.ConstantType
            override def isConstantType: _root_.scala.Boolean = True

            override def constantType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ConstantType] =
                Some(value)

            override def number: _root_.scala.Int = 23

        @SerialVersionUID((0: Long)) case class IntersectionType(value: dotty.tools.dotc.semanticdb.Type.IntersectionType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.IntersectionType
            override def isIntersectionType: _root_.scala.Boolean = True

            override def intersectionType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.IntersectionType] =
                Some(value)

            override def number: _root_.scala.Int = 17

        @SerialVersionUID((0: Long)) case class UnionType(value: dotty.tools.dotc.semanticdb.Type.UnionType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.UnionType
            override def isUnionType: _root_.scala.Boolean = True

            override def unionType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.UnionType] =
                Some(value)

            override def number: _root_.scala.Int = 18

        @SerialVersionUID((0: Long)) case class WithType(value: dotty.tools.dotc.semanticdb.Type.WithType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.WithType
            override def isWithType: _root_.scala.Boolean = True
            override def withType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.WithType] = Some(value)
            override def number: _root_.scala.Int = 19

        @SerialVersionUID((0: Long)) case class StructuralType(value: dotty.tools.dotc.semanticdb.Type.StructuralType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.StructuralType
            override def isStructuralType: _root_.scala.Boolean = True

            override def structuralType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.StructuralType] =
                Some(value)

            override def number: _root_.scala.Int = 7

        @SerialVersionUID((0: Long)) case class AnnotatedType(value: dotty.tools.dotc.semanticdb.Type.AnnotatedType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.AnnotatedType
            override def isAnnotatedType: _root_.scala.Boolean = True

            override def annotatedType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.AnnotatedType] =
                Some(value)

            override def number: _root_.scala.Int = 8

        @SerialVersionUID((0: Long)) case class ExistentialType(value: dotty.tools.dotc.semanticdb.Type.ExistentialType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.ExistentialType
            override def isExistentialType: _root_.scala.Boolean = True

            override def existentialType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ExistentialType] =
                Some(value)

            override def number: _root_.scala.Int = 9

        @SerialVersionUID((0: Long)) case class UniversalType(value: dotty.tools.dotc.semanticdb.Type.UniversalType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.UniversalType
            override def isUniversalType: _root_.scala.Boolean = True

            override def universalType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.UniversalType] =
                Some(value)

            override def number: _root_.scala.Int = 10

        @SerialVersionUID((0: Long)) case class ByNameType(value: dotty.tools.dotc.semanticdb.Type.ByNameType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.ByNameType
            override def isByNameType: _root_.scala.Boolean = True

            override def byNameType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.ByNameType] =
                Some(value)

            override def number: _root_.scala.Int = 13

        @SerialVersionUID((0: Long)) case class RepeatedType(value: dotty.tools.dotc.semanticdb.Type.RepeatedType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.RepeatedType
            override def isRepeatedType: _root_.scala.Boolean = True

            override def repeatedType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.RepeatedType] =
                Some(value)

            override def number: _root_.scala.Int = 14

        @SerialVersionUID((0: Long)) case class MatchType(value: dotty.tools.dotc.semanticdb.Type.MatchType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.MatchType
            override def isMatchType: _root_.scala.Boolean = True

            override def matchType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.MatchType] =
                Some(value)

            override def number: _root_.scala.Int = 25

        @SerialVersionUID((0: Long)) case class LambdaType(value: dotty.tools.dotc.semanticdb.Type.LambdaType) extends dotty.tools.dotc.semanticdb.TypeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Type.LambdaType
            override def isLambdaType: _root_.scala.Boolean = True

            override def lambdaType: _root_.scala.Option[dotty.tools.dotc.semanticdb.Type.LambdaType] =
                Some(value)

            override def number: _root_.scala.Int = 26

    inline val TYPE_REF_FIELD_NUMBER = 2
    inline val SINGLE_TYPE_FIELD_NUMBER = 20
    inline val THIS_TYPE_FIELD_NUMBER = 21
    inline val SUPER_TYPE_FIELD_NUMBER = 22
    inline val CONSTANT_TYPE_FIELD_NUMBER = 23
    inline val INTERSECTION_TYPE_FIELD_NUMBER = 17
    inline val UNION_TYPE_FIELD_NUMBER = 18
    inline val WITH_TYPE_FIELD_NUMBER = 19
    inline val STRUCTURAL_TYPE_FIELD_NUMBER = 7
    inline val ANNOTATED_TYPE_FIELD_NUMBER = 8
    inline val EXISTENTIAL_TYPE_FIELD_NUMBER = 9
    inline val UNIVERSAL_TYPE_FIELD_NUMBER = 10
    inline val BY_NAME_TYPE_FIELD_NUMBER = 13
    inline val REPEATED_TYPE_FIELD_NUMBER = 14
    inline val MATCH_TYPE_FIELD_NUMBER = 25
    inline val LAMBDA_TYPE_FIELD_NUMBER = 26

    def of(sealedValue: dotty.tools.dotc.semanticdb.TypeMessage.SealedValue): _root_.dotty.tools.dotc.semanticdb.TypeMessage =
        _root_.dotty.tools.dotc.semanticdb.TypeMessage(sealedValue)
    # @@protoc_insertion_point(GeneratedMessageCompanion[dotty.tools.dotc.semanticdb.Type])
