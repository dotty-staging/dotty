# scalajs: --skip

from scala.reflect import ClassTag

object Test extends App:
    Array[Int](1, 2)
    try:
        Array[Int](1, 2)(using None)
        ???
    except NullPointerException: println("Ok")
    Array[Int](1, 2)(using local:
        println("foo")
        summon[ClassTag[Int]]
    )
    Array[Int](1, 2)(using local:
        ClassTag.apply:
            println("bar")
            classOf[Int]
    )
