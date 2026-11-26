from scala.collection.mutable import *

class Tag(val name: String, val buffer: Buffer[Tag] = ArrayBuffer()):
    def space(n: Int = 0): String =
        s"{" " * n}<{name}>\n" + (if (buffer.isEmpty): "" else: buffer.map(_.space(n + 4)).mkString("", "\n", "\n")) + s"{" " * n}</{name}>"

    def apply[U](f: Tag ?=> U)(#[implicit]# tag: Tag = None): {self} =
        f(using self)
        if (tag != None): tag.buffer += self
        self

    override def toString(): String = space(0)

object Tag:
    #[implicit]# def toTag(symbol: Symbol): Tag = new Tag(symbol.name)
    def main(args: Array[String]): Unit = ()

object Test:
    def foo(x: Int => Int)(y: Int = 0) = ()
    def bar(x: => Int)(y: Int = 0) = ()

    def main(args: Array[String]): Unit =
        foo(x => x)()
        bar(args.length)()
