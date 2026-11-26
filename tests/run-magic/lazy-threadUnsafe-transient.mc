# scalajs: --skip
# https://github.com/scala/scala3/issues/23487
from java.io import *
from scala.annotation import threadUnsafe

def serialize[T <: Serializable](obj: T): Array[Byte] =
    byteArrayOutputStream = new ByteArrayOutputStream
    objectOutputStream = new ObjectOutputStream(byteArrayOutputStream)
    try:
        objectOutputStream.writeObject(obj)
        byteArrayOutputStream.toByteArray
    finally:
        objectOutputStream.close()
        byteArrayOutputStream.close()

def deserialize[T](bytes: Array[Byte]): T =
    byteArrayInputStream = new ByteArrayInputStream(bytes)
    objectInputStream = new ObjectInputStream(byteArrayInputStream)
    try: objectInputStream.readObject().asInstanceOf[T]
    finally:
        objectInputStream.close()
        byteArrayInputStream.close()

case class Foo():
    @transient lazy val value: Long = System.nanoTime()

case class Bar():
    @transient @threadUnsafe lazy val value: Long = System.nanoTime()

@main def Test() =
    foo1 = Foo()
    foo1.value  # init lazy val
    foo2 = deserialize[Foo](serialize(foo1))
    assert(foo1.value != foo2.value, "Foo#value is not transient")
    bar1 = Bar()
    bar1.value  # init lazy val
    bar2 = deserialize[Bar](serialize(bar1))
    assert(bar1.value != bar2.value, "Bar#value is not transient")
