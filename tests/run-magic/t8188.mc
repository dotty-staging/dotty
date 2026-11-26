# scalajs: --skip

object Test:
    def main(args: Array[String]): Unit =
        from java.io import ByteArrayInputStream
        from java.io import ByteArrayOutputStream
        from java.io import ObjectInputStream
        from java.io import ObjectOutputStream
        from scala.collection.concurrent import TrieMap

        def ser[T](o: T): Array[Byte] =
            baos = new ByteArrayOutputStream
            new ObjectOutputStream(baos).writeObject(o)
            baos.toByteArray()

        def deser[T](bs: Array[Byte]): T =
            new ObjectInputStream(new ByteArrayInputStream(bs)).readObject().asInstanceOf[T]

        def cloneViaSerialization[T](t: T): T = deser(ser(t))
        f = cloneViaSerialization(_: TrieMap[Int, Int])
        tm = TrieMap((1, 2))
        assert(f(f(tm)) == tm)
        assert(ser(tm).length == ser(f(tm)).length)
