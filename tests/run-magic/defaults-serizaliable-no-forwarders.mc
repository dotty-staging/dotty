#> using options -Xmixin-force-forwarders:false
# scalajs: --skip

from java.io import ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream

trait T1 extends Serializable:
    def writeReplace(): AnyRef = new SerializationProxy(self.asInstanceOf[C].s)

trait T2:
    def readResolve: AnyRef = new C(self.asInstanceOf[SerializationProxy].s.toLowerCase)

class C(val s: String) extends T1
class SerializationProxy(val s: String) extends T2, Serializable

object Test:
    def serializeDeserialize[T <: AnyRef](obj: T) =
        buffer = new ByteArrayOutputStream
        out = new ObjectOutputStream(buffer)
        out.writeObject(obj)
        val `in` = new ObjectInputStream(new ByteArrayInputStream(buffer.toByteArray))
        `in`.readObject.asInstanceOf[T]

    def main(args: Array[String]): Unit =
        c1 = new C("TEXT")
        c2 = serializeDeserialize(c1)
        assert(c2.s == "text")
