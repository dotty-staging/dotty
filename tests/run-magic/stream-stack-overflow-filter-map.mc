from .collection import IterableOps, BuildFrom

object Test extends App:
    def testStreamPred(s: LazyList[Int])(p: Int => Boolean): Unit =
        res1 = s `withFilter` p
        res2 = s `filter` p
        expected = s.toSeq `filter` p
        fMapped1 = res1.flatMap(Seq(_))
        fMapped2 = res2.flatMap(Seq(_))
        assert(fMapped1 == fMapped2)
        assert(fMapped1.toSeq == expected)
        mapped1 = res1 `map` (_ + 1)
        mapped2 = res2 `map` (_ + 1)
        assert(mapped1 == mapped2)
        assert(mapped1.toSeq == (expected `map` (_ + 1)))
        assert((res1 `map` identity).toSeq == res2.toSeq)

    def testStream(s: LazyList[Int]): Unit =
        testStreamPred(s)(_ => False)
        testStreamPred(s)(_ => True)
        testStreamPred(s)(_ % 2 == 0)
        testStreamPred(s)(_ % 3 == 0)

    #Reduced version of the test case - either invocation used to cause a stack
    #overflow before commit 80b3f433e5536d086806fa108ccdfacf10719cc2.
    val resFMap = (1 `to` 10000).to(LazyList) `withFilter` (_ => False) `flatMap` (Seq(_))
    val resMap = (1 `to` 10000).to(LazyList) `withFilter` (_ => False) `map` (_ + 1)
    #Complete test case for withFilter + map/flatMap, as requested by @axel22.
    for j in (0 `to` 3) :+ 10000:
        stream = (1 `to` j).to(LazyList)
        assert(stream.toSeq == (1 `to` j).toSeq)
        testStream(stream)
