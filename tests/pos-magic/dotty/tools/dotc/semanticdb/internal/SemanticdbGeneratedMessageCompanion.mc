# package dotty.tools.dotc.semanticdb.internal
trait SemanticdbGeneratedMessageCompanion[A <: SemanticdbGeneratedMessage] extends Serializable:
    private val _self_ : {self} = self
    type ValueType = A

    def parseFrom(input: SemanticdbInputStream): A
    """ Parses a message from a CodedInputStream."""

    open def parseFrom(input: Array[Byte]): A = parseFrom(SemanticdbInputStream.newInstance(input))

    open def merge(a: A, input: SemanticdbInputStream): A =
        """ Merges the given message with the additional fields in the steam."""
        parseFrom(a.toByteArray ++ parseFrom(input).toByteArray)
