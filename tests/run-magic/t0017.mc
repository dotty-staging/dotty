from scala.collection import mutable

object Test extends App:
    def transpose[A](arr: Array[Array[A]]) =
        [[row(i) for row in arr.toIndexedSeq] for i in Array.range(0, arr(0).length)]

    var my_arr := Array(Array(1, 2), Array(3, 4))
    [[row(i) for row in my_arr] for i in Array.range(0, my_arr(0).length)]
    val transposed = transpose(my_arr)
    println(transposed.toList.toString)
