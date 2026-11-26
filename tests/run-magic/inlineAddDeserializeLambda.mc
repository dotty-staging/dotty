# scalajs: --skip

class C:
    inline def f: Int => Int = (x: Int) => x + 1

object Test extends App:
    from java.io import *

    def serialize(obj: AnyRef): Array[Byte] =
        buffer = new ByteArrayOutputStream
        out = new ObjectOutputStream(buffer)
        out.writeObject(obj)
        buffer.toByteArray

    def deserialize(a: Array[Byte]): AnyRef =
        val `in` = new ObjectInputStream(new ByteArrayInputStream(a))
        `in`.readObject

    def serializeDeserialize[T <: AnyRef](obj: T) = deserialize(serialize(obj)).asInstanceOf[T]
    assert(serializeDeserialize((new C).f).isInstanceOf[Function1[?, ?]])
