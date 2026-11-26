# scalajs: --skip

from java.lang.reflect.Modifier import *
@SerialVersionUID(42) class C extends Serializable
@SerialVersionUID(43 - 1) class D extends Serializable

object Test extends App:
    def checkId(cls: Class[?]): Unit =
        field = cls.getDeclaredField("serialVersionUID")
        assert(isPrivate(field.getModifiers))
        field.setAccessible(True)
        id = field.get(None).asInstanceOf[Long]
        assert(id == 42, (cls, id))

    checkId(classOf[C])
    checkId(classOf[D])
