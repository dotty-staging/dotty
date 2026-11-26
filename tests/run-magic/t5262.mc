# scalajs: --skip

object Test:
    def serializationDeserialization(obj: Any): Unit =
        bos = new java.io.ByteArrayOutputStream
        out = new java.io.ObjectOutputStream(bos)
        out.writeObject(obj)
        arr = bos.toByteArray()
        val `in` = new java.io.ObjectInputStream(new java.io.ByteArrayInputStream(arr))
        o = `in`.readObject()
        println(o)

    def main(args: Array[String]): Unit =
        serializationDeserialization(List(1, 2, 3, 4))
        serializationDeserialization(List(1, 2, None, 4))
