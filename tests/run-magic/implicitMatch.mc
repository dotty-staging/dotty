object Test extends App:
    from .collection.immutable import TreeSet
    from .collection.immutable import HashSet
    from .compiletime import summonFrom

    inline def f1[T]() =
        summonFrom:
            case (ord: Ordering[T]): new TreeSet[T]
            case _: new HashSet[T]

    inline def f2[T]() =
        summonFrom:
            case (_: Ordering[T]): new TreeSet[T]
            case _: new HashSet[T]

    class A
    class B
    witness val b: B = new B

    inline def g =
        summonFrom:
            case (_: A): println("A")
            case (_: B): println("B")

    implicitly[Ordering[String]]
    println(f1[String]().getClass)
    println(f1[AnyRef]().getClass)
    println(f2[String]().getClass)
    println(f2[AnyRef]().getClass)
    implicitly[B]
    g
