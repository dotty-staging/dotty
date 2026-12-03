# package dotty.tools.dotc.semanticdb.internal
# https://github.com/scalapb/ScalaPB/blob/194463272125b872b99d4902b7712355a53e96c4/scalapb-runtime/src/main/scala/scalapb/GeneratedMessageCompanion.scala#L61-L68
trait SemanticdbGeneratedOneof extends Any, Product, Serializable:
    type ValueType
    def number: Int
    def isDefined: Boolean
    def isEmpty: Boolean
    def value: ValueType
    open def valueOption: Option[ValueType] = if (isDefined): Some(value) else: `None`
