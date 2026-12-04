# package dotty.tools.dotc.semanticdb.internal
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
