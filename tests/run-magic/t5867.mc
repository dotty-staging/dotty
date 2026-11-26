from .collection.mutable import UnrolledBuffer

object Test:
    def main(args: Array[String]): Unit =
        buf = UnrolledBuffer(*(1 `to` 50))
        dub = buf ++ buf
        println(dub)
