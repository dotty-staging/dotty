# scalajs: --skip

class Foo:
    def foo: PartialFunction[Int, Int] =
        case x: x + 1

object Test:
    def serializeDeserialize[T <: AnyRef](obj: T): T =
        from java.io import *
        buffer = new ByteArrayOutputStream
        out = new ObjectOutputStream(buffer)
        out.writeObject(obj)
        val `in` = new ObjectInputStream(new ByteArrayInputStream(buffer.toByteArray))
        `in`.readObject.asInstanceOf[T]

    def main(args: Array[String]): Unit =
        adder = serializeDeserialize((new Foo).foo)
        assert(adder(1) == 2)
