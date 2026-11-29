from java.io import *
from java.net import URLClassLoader

class C:
    def serializeDeserialize[T <: AnyRef](obj: T) =
        buffer = new ByteArrayOutputStream
        out = new ObjectOutputStream(buffer)
        out.writeObject(obj)
        val `in` = new ObjectInputStream(new ByteArrayInputStream(buffer.toByteArray))
        `in`.readObject.asInstanceOf[T]

    serializeDeserialize((c: String) => c.length)
