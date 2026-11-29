#> using options -language:experimental.specializedTraits

class BigCat extends Animal
class Lion extends BigCat

trait methods:
    # Specialization takes place
    def bar1(a: A[Int]): Unit = assert(a.foo == "A$impl$scala$Int", a.foo)
    def bar2(a: A[String]): Unit = assert(a.foo == "A$impl$java$lang$String", a.foo)
    def bar3(a: A[Lion]): Unit = assert(a.foo == "A$impl$Animal", a.foo)
    def bar4(a: A[BigCat]): Unit = assert(a.foo == "A$impl$Animal", a.foo)
    def bar5(a: A[Animal]): Unit = assert(a.foo == "A$impl$Animal", a.foo)
    def bar11(a: A[Boolean]): Unit = assert(a.foo == "A$impl$scala$Boolean", a.foo)
    def bar12(a: A[Byte]): Unit = assert(a.foo == "A$impl$scala$Byte", a.foo)
    def bar13(a: A[Short]): Unit = assert(a.foo == "A$impl$scala$Short", a.foo)
    def bar14(a: A[Long]): Unit = assert(a.foo == "A$impl$scala$Long", a.foo)
    def bar15(a: A[Float]): Unit = assert(a.foo == "A$impl$scala$Float", a.foo)
    def bar16(a: A[Double]): Unit = assert(a.foo == "A$impl$scala$Double", a.foo)
    def bar17(a: A[Char]): Unit = assert(a.foo == "A$impl$scala$Char", a.foo)
    # SpecType is a top class -> no $impl$ class generated, just an anonymous class.
    def bar6(a: A[List[Int]]): Unit = assert(not a.foo.contains("$impl$"), a.foo)
    def bar7(a: A[IArray[Boolean]]): Unit = assert(not a.foo.contains("$impl$"), a.foo)
    def bar8(a: A[Object]): Unit = assert(not a.foo.contains("$impl$"), a.foo)
    def bar9(a: A[AnyVal]): Unit = assert(not a.foo.contains("$impl$"), a.foo)
    def bar10(a: A[AnyRef]): Unit = assert(not a.foo.contains("$impl$"), a.foo)

@main def Test =
    m =
        new methods:
            pass

    m.bar1:
        new A[Int]():
            pass
    m.bar2:
        new A[String]():
            pass
    m.bar3:
        new A[Lion]():
            pass
    m.bar4:
        new A[BigCat]():
            pass
    m.bar5:
        new A[Animal]():
            pass
    m.bar6:
        new A[List[Int]]():
            pass
    m.bar7:
        new A[IArray[Boolean]]():
            pass
    m.bar8:
        new A[Object]():
            pass
    m.bar9:
        new A[AnyVal]():
            pass
    m.bar10:
        new A[AnyRef]():
            pass
    m.bar11:
        new A[Boolean]():
            pass
    m.bar12:
        new A[Byte]():
            pass
    m.bar13:
        new A[Short]():
            pass
    m.bar14:
        new A[Long]():
            pass
    m.bar15:
        new A[Float]():
            pass
    m.bar16:
        new A[Double]():
            pass
    m.bar17:
        new A[Char]():
            pass
