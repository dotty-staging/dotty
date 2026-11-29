# scalajs: --skip

#[* Test the @throws annotation ]#
from java.io import IOException

object TestThrows:
    trait Foo:
        @throws(classOf[IOException]) def read(): Int
        @throws(classOf[ClassCastException]) @throws(classOf[IOException]) def readWith2(): Int
        @throws(classOf[IOException]) @Deprecated @throws(classOf[NullPointerException]) def readMixed(): Int
        @Deprecated @throws(classOf[IOException]) @throws(classOf[NullPointerException]) def readMixed2(): Int
        @Deprecated def readNoEx(): Int

    class ThrowsCtor #[@throws(classOf[IOException])]# ():
        def value: Int = 0

    def checkConstructor(cls: Class[?]): Unit =
        name = cls.getSimpleName
        ctor = cls.getConstructor()
        println(name + " throws: " + ctor.getExceptionTypes.mkString("", ", ", ""))
        annots = ctor.getDeclaredAnnotations.map(_.annotationType)
        annotStr = annots.mkString("", ", ", "")
        println(name + " annotations:" + (if annotStr.isEmpty: "" else: " " + annotStr))

    def checkMethod(cls: Class[?], name: String): Unit =
        method = cls.getMethod(name)
        println(name + " throws: " + method.getExceptionTypes.mkString("", ", ", ""))
        annots = method.getDeclaredAnnotations.map(_.annotationType)
        println(name + " annotations: " + annots.mkString("", ", ", ""))

    def run(cls: Class[?]): Unit =
        checkMethod(cls, "read")
        checkMethod(cls, "readWith2")
        checkMethod(cls, "readMixed")
        checkMethod(cls, "readMixed2")
        checkMethod(cls, "readNoEx")

object Test:
    def main(args: Array[String]): Unit =
        TestThrows.run(classOf[TestThrows.Foo])
        TestThrows.checkConstructor(classOf[TestThrows.ThrowsCtor])
        println("Testing mirror class")
        TestThrows.run(Class.forName("TL"))
