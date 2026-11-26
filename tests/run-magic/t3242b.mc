from scala.collection.immutable import *

object Test:
    def test(n: Int) =
        var vb := new VectorBuilder[Int]
        for i in 0 `until` n: vb += i
        v = vb.result()
        assert(v == (0 `until` n), "not same as (0 until " + n + "): " + v)

    def main(args: Array[String]): Unit = for i in 0 `until` 2000: test(i)
