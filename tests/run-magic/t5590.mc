# scalajs: --skip

from java.io import *
from .collection import *

object Test:
    def check(obj: AnyRef): Unit =
        println(obj)
        bos = new ByteArrayOutputStream
        out = new ObjectOutputStream(bos)
        out.writeObject(obj)
        arr = bos.toByteArray()
        val `in` = new ObjectInputStream(new ByteArrayInputStream(arr))
        deser = `in`.readObject()
        println(deser)

    def main(args: Array[String]): Unit =
        lhm = mutable.LinkedHashMap(("a", "a"), ("b", "b"), ("c", "c"))
        lhs = mutable.LinkedHashSet("a", "b", "c", "d", "e")
        check(lhm)
        check(lhs)
