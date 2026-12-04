# package dotty.tools.dotc.semanticdb.internal
trait SemanticdbGeneratedSealedOneof extends Any, Product, Serializable:
    type MessageType <: SemanticdbGeneratedMessage
    def isEmpty: Boolean
    def isDefined: Boolean
    def asMessage: MessageType
