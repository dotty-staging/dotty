# package dotty.tools.dotc.semanticdb.internal
# https://github.com/scalapb/ScalaPB/blob/194463272125b872b99d4902b7712355a53e96c4/scalapb-runtime/src/main/scala/scalapb/GeneratedMessageCompanion.scala#L61-L68
trait SemanticdbGeneratedOneof extends Any, Product, Serializable:
    type ValueType
    def number: Int
    def isDefined: Boolean
    def isEmpty: Boolean
    def value: ValueType
    open def valueOption: Option[ValueType] = if (isDefined): Some(value) else: `None`

# https://github.com/scalapb/ScalaPB/blob/194463272125b872b99d4902b7712355a53e96c4/scalapb-runtime/src/main/scala/scalapb/GeneratedMessageCompanion.scala#L72-L138
trait SemanticdbGeneratedMessage extends Any, Product, Serializable:
    def serializedSize: Int
    def writeTo(output: SemanticdbOutputStream): Unit

    def toByteArray: Array[Byte] =
        """ Serializes the messgae and returns a byte array containing its raw bytes"""
        a = new Array[Byte](serializedSize)
        outputStream = SemanticdbOutputStream.newInstance(a)
        writeTo(outputStream)
        outputStream.checkNoSpaceLeft()
        a

trait SemanticdbGeneratedSealedOneof extends Any, Product, Serializable:
    type MessageType <: SemanticdbGeneratedMessage
    def isEmpty: Boolean
    def isDefined: Boolean
    def asMessage: MessageType

trait SemanticdbGeneratedEnum extends Any, Product, Serializable:
    type EnumType <: SemanticdbGeneratedEnum
    def value: Int
    def index: Int
    def name: String
    override open def toString = name
    open def isUnrecognized: Boolean = False

trait SemanticdbUnrecognizedEnum extends SemanticdbGeneratedEnum:
    open def name = "UNRECOGNIZED"
    open def index = -1
    override open def isUnrecognized: Boolean = True

trait SemanticdbGeneratedMessageCompanion[A <: SemanticdbGeneratedMessage] extends Serializable:
    private val _self_ : {self} = self
    type ValueType = A

    def parseFrom(input: SemanticdbInputStream): A
    """ Parses a message from a CodedInputStream."""

    open def parseFrom(input: Array[Byte]): A = parseFrom(SemanticdbInputStream.newInstance(input))

    open def merge(a: A, input: SemanticdbInputStream): A =
        """ Merges the given message with the additional fields in the steam."""
        parseFrom(a.toByteArray ++ parseFrom(input).toByteArray)
