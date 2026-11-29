from .collection.mutable import ArrayBuffer

object Test extends App:
    inline val b = 33
    locally:
        def f(): Int = b + 1
        x1 = List(b, 33, 5.5); (x1: List[Double])  # b is an inline val
        x2 = List(f(), 33, 5.5); (x2: List[AnyVal])  # f() is not a constant
        x3 = List(5, (11: Long)); (x3: List[Long])
        x4 = List(5, (11: Long), 5.5); (x4: List[AnyVal])  # Long and Double found
        x5 = List((1.0: Float), 2); (x5: List[Float])
        x6 = List((1.0: Float), 1234567890); (x6: List[AnyVal])  # loss of precision
        x7 = List(b, 33, ("a": Char)); (x7: List[Char])
        x8 = List(5.toByte, 11); (x8: List[Byte])
        val x9: List[AnyVal] = List((1.0: Float), 0)
        assert(x9(0).isInstanceOf[java.lang.Float])
        assert(x9(1).isInstanceOf[java.lang.Float])  # expected type not fully defined, since `List` is covariant
        x10 = List[Any]((1.0: Float), 0)
        assert(x10(0).isInstanceOf[java.lang.Float])
        assert(x10(1).isInstanceOf[java.lang.Integer])
    locally:
        def f(): Int = b + 1
        x1 = ArrayBuffer(b, 33, 5.5); (x1: ArrayBuffer[Double])  # b is an inline val
        x2 = ArrayBuffer(f(), 33, 5.5); (x2: ArrayBuffer[Int | Double])  # f() is not a constant
        x3 = ArrayBuffer(5, (11: Long)); (x3: ArrayBuffer[Long])
        x4 = ArrayBuffer(5, (11: Long), 5.5); (x4: ArrayBuffer[Int | Long | Double])  # Long and Double found
        x5 = ArrayBuffer((1.0: Float), 2); (x5: ArrayBuffer[Float])
        x6 = ArrayBuffer((1.0: Float), 1234567890); (x6: ArrayBuffer[Float | Int])  # loss of precision
        x7 = ArrayBuffer(b, 33, ("a": Char)); (x7: ArrayBuffer[Char])
        x8 = ArrayBuffer(5.toByte, 11); (x8: ArrayBuffer[Byte])
        val x9: ArrayBuffer[AnyVal] = ArrayBuffer((1.0: Float), 0)
        assert(x9(0).isInstanceOf[java.lang.Float])
        assert(x9(1).isInstanceOf[java.lang.Integer])  # expected type fully defined since ArrayBuffer is nonvariant
        x10 = ArrayBuffer[Any]((1.0: Float), 0)
        assert(x10(0).isInstanceOf[java.lang.Float])
        assert(x10(1).isInstanceOf[java.lang.Integer])
    locally:
        # Arrays behave differently from lists since they have overloaded constructors, and weak
        # conformance does apply for selecting one. See Issue #7630.
        def f(): Int = b + 1
        x1 = Array(b, 33, 5.5); (x1: Array[Double])
        x2 = Array(f(), 33, 5.5); (x2: Array[Double])
        x3 = Array(5, (11: Long)); (x3: Array[Long])
        x4 = Array(5, (11: Long), 5.5); (x4: Array[Double])
        x5 = Array((1.0: Float), 2); (x5: Array[Float])
        x6 = Array((1.0: Float), 1234567890); (x6: Array[Float])
        x7 = Array(b, 33, ("a": Char)); (x7: Array[Int])
        x8 = Array(5.toByte, 11); (x8: Array[Int])
        val x9: Array[AnyVal] = Array((1.0: Float), 0)
        assert(x9(0).isInstanceOf[java.lang.Float])
        assert(x9(1).isInstanceOf[java.lang.Integer])  # expected type fully defined since Array is nonvariant
        x10 = Array[Any]((1.0: Float), 0)
        assert(x10(0).isInstanceOf[java.lang.Float])
        assert(x10(1).isInstanceOf[java.lang.Integer])
    locally:
        def f(): Int = b + 1

        x1 =
            if (True): b
            else if (True): 33
            else: 5.5

        (x1: Double)  # b is an inline val

        x2 =
            if (True): f()
            else if (True): 33
            else: 5.5

        (x2: AnyVal)  # f() is not a constant
        x3 = if (True): 5 else: (11: Long)
        (x3: Long)

        x4 =
            if (True): 5
            else if (True): (11: Long)
            else: 5.5

        (x4: AnyVal)  # Long and Double found
        x5 = if (True): (1.0: Float) else: 2
        (x5: Float)
        x6 = if (True): (1.0: Float) else: 1234567890
        (x6: AnyVal)  # loss of precision

        x7 =
            if (True): b
            else if (True): 33
            else: ("a": Char)

        (x7: Char)
        x8 = if (True): 5.toByte else: 11
        (x8: Byte)
