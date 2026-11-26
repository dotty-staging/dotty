# scalajs: --skip

case class Foo(s: String)

object Test:
    def main(args: Array[String]): Unit =
        foo = Foo("bar")
        assert(foo.isInstanceOf[Serializable])
        assert(SerDes.serializeDeserialize[Foo](foo) == foo)

# From https://github.com/scala/scala/pull/5278
object SerDes:
    from java.io import *

    def assertNotSerializable(a: AnyRef): Unit =
        try:
            serialize(a)
            assert(False)
        except NotSerializableException: ()
    # okay

    def serialize(obj: AnyRef): Array[Byte] =
        buffer = new ByteArrayOutputStream
        out = new ObjectOutputStream(buffer)
        out.writeObject(obj)
        buffer.toByteArray

    def deserialize(a: Array[Byte]): AnyRef =
        val `in` = new ObjectInputStream(new ByteArrayInputStream(a))
        `in`.readObject

    def serializeDeserialize[T <: AnyRef](obj: T) = deserialize(serialize(obj)).asInstanceOf[T]
