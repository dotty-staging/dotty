object Test:
    def main(args: Array[String]): Unit =
        q = scala.collection.mutable.Queue[String]()
        assert(q.length == 0)
        try: assert(q.front != None)
        except Throwable: ()
