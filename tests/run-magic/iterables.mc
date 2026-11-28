from scala.collection import mutable, StrictOptimizedIterableOps

object Test extends App:
    class Test(n: Int) extends Iterable[Int]:
        private var i := 0

        def iterator =
            new Iterator[Int]:
                def hasNext = i < n

                def next =
                    if (hasNext):
                        v = i
                        i += 1
                        v
                    else: raise new IndexOutOfBoundsException("empty iterator")

    class TestStrict(n: Int) extends Test(n), StrictOptimizedIterableOps[Int, Iterable, Iterable[Int]]
    local:
        x = new Test(10)
        println(x.isEmpty)
        println(x.mkString(","))
    local:
        x = new Test(10)
        println(x.filter(_ > 4).mkString(","))
    local:
        x = new Test(10)
        y = x.partition(_ % 2 == 0)
        println(y._1.mkString(","))  # evens
        println(y._2.mkString(","))  # empty, creates two iterators
    local:
        x = new TestStrict(10)
        y = x.partition(_ % 2 == 0)
        println(y._1.mkString(","))  # evens
        println(y._2.mkString(","))  # odds
