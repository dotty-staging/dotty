from scala.collection import BuildFrom
def diffs(ns: IArray[Long]): IArray[Long] = ns.lazyZip(ns.tail).map((a, b) => b - a)

def diffsB(ns: IArray[Long])(bf: BuildFrom[IArray[Long], Long, IArray[Long]]): IArray[Long] =
    ns.lazyZip(ns.tail).map((a, b) => b - a)(using bf)

@main def Test: Unit =
    val explicit: BuildFrom[IArray[Long], Long, IArray[Long]] =
        scala.collection.BuildFrom.buildFromIArray[Long]

    val contextual: BuildFrom[IArray[Long], Long, IArray[Long]] =
        summon[BuildFrom[IArray[Long], Long, IArray[Long]]]

    val contextualWide: BuildFrom[IArray[Any], Long, IArray[Long]] =
        summon[BuildFrom[IArray[Any], Long, IArray[Long]]]

    assert(explicit.getClass == contextual.getClass)  # check default is same implementation.
    assert(explicit.getClass == contextualWide.getClass)  # check default is same implementation.
    assert:
        diffs(IArray((1: Long), (3: Long), (6: Long), (10: Long))).sameElements:
            IArray((2: Long), (3: Long), (4: Long))
    assert:
        diffsB(IArray((1: Long), (3: Long), (6: Long), (10: Long)))(contextual).sameElements:
            IArray((2: Long), (3: Long), (4: Long))
    assert:
        diffsB(IArray((1: Long), (3: Long), (6: Long), (10: Long)))(contextualWide).sameElements:
            IArray((2: Long), (3: Long), (4: Long))
