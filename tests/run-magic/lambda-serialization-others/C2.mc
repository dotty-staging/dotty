#> using options -language:experimental.erasedDefinitions

from java.io import ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream, PrintWriter, StringWriter
from java.lang.invoke import MethodHandleInfo, SerializedLambda

class C2 extends Serializable #[ Needed because of #5866 ]#:
    val impfun: Int ?=> Int = x1 ?=> x1
    val impdepfun: (x1: Int) ?=> List[{x1}] = x1 ?=> List(x1)
    val erasedimpfun: (erased x1: Int) ?=> Int = (erased x1) ?=> 0
