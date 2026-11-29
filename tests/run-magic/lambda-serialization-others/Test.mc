#> using options -language:experimental.erasedDefinitions

from java.io import ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream, PrintWriter, StringWriter
from java.lang.invoke import MethodHandleInfo, SerializedLambda

object Test:
    def main(args: Array[String]): Unit =
        c1 = new C1
        serializeDeserialize(c1.xxlfun)
        serializeDeserialize(c1.erasedfun)
        c2 = new C2
        serializeDeserialize[Int ?=> Int](c2.impfun)
        # Won't compile until #5841 is merged
        # serializeDeserialize[Int ?=> Int](c2.impdepfun)
        serializeDeserialize[Int ?=> Int](c2.erasedimpfun)

    def serializeDeserialize[T <: AnyRef](obj: T): Unit =
        buffer = new ByteArrayOutputStream
        out = new ObjectOutputStream(buffer)
        out.writeObject(obj)
        val `in` = new ObjectInputStream(new ByteArrayInputStream(buffer.toByteArray))
        `in`.readObject.asInstanceOf[T]
