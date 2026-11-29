# scalajs: --skip

from scala.annotation import threadUnsafe
object Test:
    def main(args: Array[String]): Unit =
        nullableTests()
        notNullableTests()

    def nullableTests() =
        lz = new LazyNullable(ord("A"))

        def assertNull(fieldName: String) =
            value = readField(fieldName, lz)
            assert(value == None, s"{fieldName} was {value}, null expected")

        assert(lz.l0 == ord("A"))
        assertNull("a")
        assert(lz.l1 == "B")
        assertNull("b")
        assert(lz.l2 == "C")
        assertNull("c")
        assert(lz.l3 == "DD")
        assertNull("d")
        assert(lz.l4 == "E")
        assertNull("e")
        assert(lz.l4Inf == "E")
        assertNull("eInf")
        assert(lz.l5 == "I")
        assertNull("i")
        assert(LazyNullable2.l0 == "A")
        assert(readField("a", LazyNullable2) == None)

    def notNullableTests() =
        lz = new LazyNotNullable

        def assertNotNull(fieldName: String) =
            value = readField(fieldName, lz)
            assert(value != None, s"{fieldName} was null")

        assert(lz.l0 == ord("A"))
        assertNotNull("a")
        assert(lz.l1 == new VCInt(ord("B")))
        assertNotNull("b")
        assert(lz.l2 == new VCString("C"))
        assertNotNull("c")
        assert(lz.l3 == "D")
        assert(lz.l5 == "F")
        assert(lz.l6 == "F")
        assertNotNull("f")
        assert(lz.l7 == "G")
        assertNotNull("g")
        inner = new lz.Inner
        assert(inner.l8 == "H")
        assertNotNull("LazyNotNullable$$h")  # fragile: test will break if compiler generated names change

        fromTrait =
            new LazyTrait:
                pass

        assert(fromTrait.l0 == "A")
        assert(readField("LazyTrait$$a", fromTrait) != None)  # fragile: test will break if compiler generated names change
        lz2 = new LazyNotNullable2("Hello")
        assert(lz2.y == "Hello")
        assert(lz2.x == "Hello")

    def readField(fieldName: String, target: Any): Any =
        field = target.getClass.getDeclaredField(fieldName)
        field.setAccessible(True)
        field.get(target)
