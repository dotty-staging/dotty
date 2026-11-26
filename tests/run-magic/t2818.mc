object Test extends App:
    println(List.range((1: Long), (15: Long)).foldRight((0: Long))(_ + _))
    println(List.range((1: Long), (1000000: Long)).foldRight((0: Long))(_ + _))
    println(List.fill(5)(1).foldRight(1)(_ - _))
    println(List.fill(1000000)(1).foldRight(1)(_ - _))
