#> using options -language:experimental.erasedDefinitions

from java.io import ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream, PrintWriter, StringWriter
from java.lang.invoke import MethodHandleInfo, SerializedLambda

class C1:
    val xxlfun =
        (x1: Int, x2: String, x3: Int, x4: Int, x5: Int, x6: Int, x7: Int, x8: Int, x9: Int, x10: Int, x11: Int, x12: Int, x13: Int, x14: Int, x15: Int, x16: Int, x17: Int, x18: Int, x19: Int, x20: Int, x21: Int, x22: Int, x23: Int, x24: Int, x25: Int, x26: Int) =>
            x2 + x1

    val depfun: (x1: Int) => List[{x1}] = x1 => List(x1)
    val erasedfun: (erased x1: Int) => Int = (erased x1) => 0
