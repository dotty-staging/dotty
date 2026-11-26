object Test extends App:
    val s: Seq[Int] = LazyList.`from`(1)
    val res0 = s.map(a => 2).head
    val res1 = LazyList.`from`(1).flatMap(a => List(1)).head
    println(([a for a in LazyList.`from`(1) for b in 1 `to` 5 if a > 10]).head)
    println(([a for a in LazyList.`from`(1) for b in 1 `to` a if a > 10]).head)
