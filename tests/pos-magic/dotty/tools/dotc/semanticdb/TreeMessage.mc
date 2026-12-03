# package dotty.tools.dotc.semanticdb
from .dotty.tools.dotc.semanticdb.internal import *
from scala.annotation.internal import sharable
from .Tree import ApplyTree, FunctionTree, IdTree, LiteralTree, MacroExpansionTree, OriginalTree, SelectTree, TypeApplyTree

@SerialVersionUID((0: Long)) case class TreeMessage(sealedValue: dotty.tools.dotc.semanticdb.TreeMessage.SealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.Empty) extends SemanticdbGeneratedMessage:
    derive CanEqual
    @transient @sharable private var __serializedSizeMemoized: _root_.scala.Int := 0

    private def __computeSerializedSize(): _root_.scala.Int =
        var __size := 0
        if (sealedValue.applyTree.isDefined):
            __value = sealedValue.applyTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.functionTree.isDefined):
            __value = sealedValue.functionTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.idTree.isDefined):
            __value = sealedValue.idTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.literalTree.isDefined):
            __value = sealedValue.literalTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.macroExpansionTree.isDefined):
            __value = sealedValue.macroExpansionTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.originalTree.isDefined):
            __value = sealedValue.originalTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.selectTree.isDefined):
            __value = sealedValue.selectTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        if (sealedValue.typeApplyTree.isDefined):
            __value = sealedValue.typeApplyTree.get
            __size += 1 + SemanticdbOutputStream.computeUInt32SizeNoTag(__value.serializedSize) + __value.serializedSize
        __size

    override def serializedSize: _root_.scala.Int =
        var __size := __serializedSizeMemoized
        if (__size == 0):
            __size := __computeSerializedSize() + 1
            __serializedSizeMemoized := __size
        __size - 1

    def writeTo(`_output__`: SemanticdbOutputStream): _root_.scala.Unit =
        sealedValue.applyTree.foreach: __v =>
            __m = __v
            _output__.writeTag(1, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.functionTree.foreach: __v =>
            __m = __v
            _output__.writeTag(2, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.idTree.foreach: __v =>
            __m = __v
            _output__.writeTag(3, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.literalTree.foreach: __v =>
            __m = __v
            _output__.writeTag(4, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.macroExpansionTree.foreach: __v =>
            __m = __v
            _output__.writeTag(5, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.originalTree.foreach: __v =>
            __m = __v
            _output__.writeTag(6, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.selectTree.foreach: __v =>
            __m = __v
            _output__.writeTag(7, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)
        sealedValue.typeApplyTree.foreach: __v =>
            __m = __v
            _output__.writeTag(8, 2)
            _output__.writeUInt32NoTag(__m.serializedSize)
            __m.writeTo(_output__)

    def getApplyTree: dotty.tools.dotc.semanticdb.Tree.ApplyTree =
        sealedValue.applyTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.ApplyTree.defaultInstance)

    def withApplyTree(__v: dotty.tools.dotc.semanticdb.Tree.ApplyTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.ApplyTree(__v))

    def getFunctionTree: dotty.tools.dotc.semanticdb.Tree.FunctionTree =
        sealedValue.functionTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.FunctionTree.defaultInstance)

    def withFunctionTree(__v: dotty.tools.dotc.semanticdb.Tree.FunctionTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.FunctionTree(__v))

    def getIdTree: dotty.tools.dotc.semanticdb.Tree.IdTree =
        sealedValue.idTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.IdTree.defaultInstance)

    def withIdTree(__v: dotty.tools.dotc.semanticdb.Tree.IdTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.IdTree(__v))

    def getLiteralTree: dotty.tools.dotc.semanticdb.Tree.LiteralTree =
        sealedValue.literalTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.LiteralTree.defaultInstance)

    def withLiteralTree(__v: dotty.tools.dotc.semanticdb.Tree.LiteralTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.LiteralTree(__v))

    def getMacroExpansionTree: dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree =
        sealedValue.macroExpansionTree.getOrElse:
            dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree.defaultInstance

    def withMacroExpansionTree(__v: dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.MacroExpansionTree(__v))

    def getOriginalTree: dotty.tools.dotc.semanticdb.Tree.OriginalTree =
        sealedValue.originalTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.OriginalTree.defaultInstance)

    def withOriginalTree(__v: dotty.tools.dotc.semanticdb.Tree.OriginalTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.OriginalTree(__v))

    def getSelectTree: dotty.tools.dotc.semanticdb.Tree.SelectTree =
        sealedValue.selectTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.SelectTree.defaultInstance)

    def withSelectTree(__v: dotty.tools.dotc.semanticdb.Tree.SelectTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.SelectTree(__v))

    def getTypeApplyTree: dotty.tools.dotc.semanticdb.Tree.TypeApplyTree =
        sealedValue.typeApplyTree.getOrElse(dotty.tools.dotc.semanticdb.Tree.TypeApplyTree.defaultInstance)

    def withTypeApplyTree(__v: dotty.tools.dotc.semanticdb.Tree.TypeApplyTree): TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.TypeApplyTree(__v))

    def clearSealedValue: TreeMessage =
        copy(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.Empty)

    def withSealedValue(__v: dotty.tools.dotc.semanticdb.TreeMessage.SealedValue): TreeMessage =
        copy(sealedValue = __v)

    def toTree: dotty.tools.dotc.semanticdb.Tree =
        dotty.tools.dotc.semanticdb.Tree.TreeTypeMapper.toCustom(self)
    # @@protoc_insertion_point(GeneratedMessage[dotty.tools.dotc.semanticdb.Tree])

object TreeMessage extends SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.TreeMessage]:
    witness def messageCompanion: SemanticdbGeneratedMessageCompanion[dotty.tools.dotc.semanticdb.TreeMessage] =
        self

    def parseFrom(`_input__`: SemanticdbInputStream): dotty.tools.dotc.semanticdb.TreeMessage =
        var __sealedValue: dotty.tools.dotc.semanticdb.TreeMessage.SealedValue :=
            dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.Empty

        var _done__ := False
        while (not _done__):
            _tag__ = _input__.readTag()
            match _tag__ :
            case 0: _done__ := True
            case 10:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.ApplyTree:
                        __sealedValue.applyTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.ApplyTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 18:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.FunctionTree:
                        __sealedValue.functionTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.FunctionTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 26:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.IdTree:
                        __sealedValue.idTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.IdTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 34:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.LiteralTree:
                        __sealedValue.literalTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.LiteralTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 42:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.MacroExpansionTree:
                        __sealedValue.macroExpansionTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 50:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.OriginalTree:
                        __sealedValue.originalTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.OriginalTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 58:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.SelectTree:
                        __sealedValue.selectTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.SelectTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case 66:
                __sealedValue :=
                    dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.TypeApplyTree:
                        __sealedValue.typeApplyTree.fold(LiteParser.readMessage[dotty.tools.dotc.semanticdb.Tree.TypeApplyTree](_input__)):
                            LiteParser.readMessage(_input__, _)
            case tag: _input__.skipField(tag)
        dotty.tools.dotc.semanticdb.TreeMessage(sealedValue = __sealedValue)

    lazy val defaultInstance =
        dotty.tools.dotc.semanticdb.TreeMessage(sealedValue = dotty.tools.dotc.semanticdb.TreeMessage.SealedValue.Empty)

    sealed trait SealedValue extends SemanticdbGeneratedOneof:
        derive CanEqual
        def isEmpty: _root_.scala.Boolean = False
        def isDefined: _root_.scala.Boolean = True
        def isApplyTree: _root_.scala.Boolean = False
        def isFunctionTree: _root_.scala.Boolean = False
        def isIdTree: _root_.scala.Boolean = False
        def isLiteralTree: _root_.scala.Boolean = False
        def isMacroExpansionTree: _root_.scala.Boolean = False
        def isOriginalTree: _root_.scala.Boolean = False
        def isSelectTree: _root_.scala.Boolean = False
        def isTypeApplyTree: _root_.scala.Boolean = False
        def applyTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.ApplyTree] = _root_.scala.`None`

        def functionTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.FunctionTree] =
            _root_.scala.`None`

        def idTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.IdTree] = _root_.scala.`None`

        def literalTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.LiteralTree] =
            _root_.scala.`None`

        def macroExpansionTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree] =
            _root_.scala.`None`

        def originalTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.OriginalTree] =
            _root_.scala.`None`

        def selectTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.SelectTree] =
            _root_.scala.`None`

        def typeApplyTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.TypeApplyTree] =
            _root_.scala.`None`

    object SealedValue:
        @SerialVersionUID((0: Long)) case object Empty extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            type ValueType = _root_.scala.Nothing
            override def isEmpty: _root_.scala.Boolean = True
            override def isDefined: _root_.scala.Boolean = False
            override def number: _root_.scala.Int = 0
            override def value: _root_.scala.Nothing = raise new java.util.NoSuchElementException("Empty.value")

        @SerialVersionUID((0: Long)) case class ApplyTree(value: dotty.tools.dotc.semanticdb.Tree.ApplyTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.ApplyTree
            override def isApplyTree: _root_.scala.Boolean = True

            override def applyTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.ApplyTree] =
                Some(value)

            override def number: _root_.scala.Int = 1

        @SerialVersionUID((0: Long)) case class FunctionTree(value: dotty.tools.dotc.semanticdb.Tree.FunctionTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.FunctionTree
            override def isFunctionTree: _root_.scala.Boolean = True

            override def functionTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.FunctionTree] =
                Some(value)

            override def number: _root_.scala.Int = 2

        @SerialVersionUID((0: Long)) case class IdTree(value: dotty.tools.dotc.semanticdb.Tree.IdTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.IdTree
            override def isIdTree: _root_.scala.Boolean = True
            override def idTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.IdTree] = Some(value)
            override def number: _root_.scala.Int = 3

        @SerialVersionUID((0: Long)) case class LiteralTree(value: dotty.tools.dotc.semanticdb.Tree.LiteralTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.LiteralTree
            override def isLiteralTree: _root_.scala.Boolean = True

            override def literalTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.LiteralTree] =
                Some(value)

            override def number: _root_.scala.Int = 4

        @SerialVersionUID((0: Long)) case class MacroExpansionTree(value: dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree
            override def isMacroExpansionTree: _root_.scala.Boolean = True

            override def macroExpansionTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.MacroExpansionTree] =
                Some(value)

            override def number: _root_.scala.Int = 5

        @SerialVersionUID((0: Long)) case class OriginalTree(value: dotty.tools.dotc.semanticdb.Tree.OriginalTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.OriginalTree
            override def isOriginalTree: _root_.scala.Boolean = True

            override def originalTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.OriginalTree] =
                Some(value)

            override def number: _root_.scala.Int = 6

        @SerialVersionUID((0: Long)) case class SelectTree(value: dotty.tools.dotc.semanticdb.Tree.SelectTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.SelectTree
            override def isSelectTree: _root_.scala.Boolean = True

            override def selectTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.SelectTree] =
                Some(value)

            override def number: _root_.scala.Int = 7

        @SerialVersionUID((0: Long)) case class TypeApplyTree(value: dotty.tools.dotc.semanticdb.Tree.TypeApplyTree) extends dotty.tools.dotc.semanticdb.TreeMessage.SealedValue:
            derive CanEqual
            type ValueType = dotty.tools.dotc.semanticdb.Tree.TypeApplyTree
            override def isTypeApplyTree: _root_.scala.Boolean = True

            override def typeApplyTree: _root_.scala.Option[dotty.tools.dotc.semanticdb.Tree.TypeApplyTree] =
                Some(value)

            override def number: _root_.scala.Int = 8

    inline val APPLY_TREE_FIELD_NUMBER = 1
    inline val FUNCTION_TREE_FIELD_NUMBER = 2
    inline val ID_TREE_FIELD_NUMBER = 3
    inline val LITERAL_TREE_FIELD_NUMBER = 4
    inline val MACRO_EXPANSION_TREE_FIELD_NUMBER = 5
    inline val ORIGINAL_TREE_FIELD_NUMBER = 6
    inline val SELECT_TREE_FIELD_NUMBER = 7
    inline val TYPE_APPLY_TREE_FIELD_NUMBER = 8

    def of(sealedValue: dotty.tools.dotc.semanticdb.TreeMessage.SealedValue): _root_.dotty.tools.dotc.semanticdb.TreeMessage =
        _root_.dotty.tools.dotc.semanticdb.TreeMessage(sealedValue)
    # @@protoc_insertion_point(GeneratedMessageCompanion[dotty.tools.dotc.semanticdb.Tree])
