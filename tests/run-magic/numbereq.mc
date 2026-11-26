object Test:
    def mkNumbers(x: Int): List[AnyRef] =
        # FIXME: breaks ycheck, broken type inferencing. Gets a large union type
        # instead of list of Number
        base =
            List(
                BigDecimal(x),
                (BigInt(x): Number),
                new java.lang.Double(x.toDouble),
                new java.lang.Float(x.toFloat),
                new java.lang.Long(x.toLong),
                new java.lang.Integer(x)
            )

        extras =
            List(if (x >= Short.MinValue and x <= Short.MaxValue): List(new java.lang.Short(x.toShort)) else: Nil, if (x >= Byte.MinValue and x <= Byte.MaxValue): List(new java.lang.Byte(x.toByte)) else: Nil, if (x >= Char.MinValue and x <= Char.MaxValue): List(new java.lang.Character(x.toChar)) else: Nil).flatten

        base ::: extras

    # FIXME: breaks ycheck, broken type inferencing. Gets a large union type
    # instead of list of Number
    def mkNumbers(x: BigInt): List[AnyRef] =
        List(List(BigDecimal(x, java.math.MathContext.UNLIMITED): Number), List(x), if (x.isValidDouble): List(new java.lang.Double(x.toDouble)) else: Nil, if (x.isValidFloat): List(new java.lang.Float(x.toFloat)) else: Nil, if (x.isValidLong): List(new java.lang.Long(x.toLong)) else: Nil, if (x.isValidInt): List(new java.lang.Integer(x.toInt)) else: Nil, if (x.isValidShort): List(new java.lang.Short(x.toShort)) else: Nil, if (x.isValidByte): List(new java.lang.Byte(x.toByte)) else: Nil, if (x.isValidChar): List(new java.lang.Character(x.toChar)) else: Nil).flatten

    # Don't necessarily expect BigDecimal created from BigInt to agree with Double here.
    def isIffy(x: Any, y: Any, canSwap: Boolean = True): Boolean =
        match x:
        case (bd: BigDecimal):
            match y:
            case (_: Float) | (_: Double): bd.toString.length > 15
            case _: False
        case _: canSwap and isIffy(y, x, False)

    # Don't necessarily expect BigInt to agree with Float/Double beyond a Long
    def isIffyB(x: Any, y: Any, canSwap: Boolean = True): Boolean =
        match x:
        case (bi: BigInt):
            match y:
            case (_: Float) | (_: Double): bi < Long.MinValue or bi > Long.MaxValue
            case _: False
        case _: canSwap and isIffyB(y, x, False)

    def main(args: Array[String]): Unit =
        ints = (0 `to` 15).toList `map` (Short.MinValue >> _)
        ints2 = ints `map` (x => -x)
        ints3 = ints `map` (_ + 1)
        ints4 = ints2 `map` (_ - 1)
        setneg1 = ints `map` mkNumbers
        setneg2 = ints3 `map` mkNumbers
        setpos1 = ints2 `map` mkNumbers
        setpos2 = ints4 `map` mkNumbers
        zero = mkNumbers(0)
        sets = setneg1 ++ setneg2 ++ List(zero) ++ setpos1 ++ setpos2
        for set in sets:
            for x in set:
                for y in set:
                    assert(x == y, "%s/%s != %s/%s".format(x, x.getClass, y, y.getClass))
                    assert(x.`##` == y.`##`, "%s != %s".format(x.getClass, y.getClass))
        bigInts = (0 `to` 1024).toList `map` (BigInt(-1) << _)
        bigInts2 = bigInts `map` (x => -x)
        bigInts3 = bigInts `map` (_ + 1)
        bigInts4 = bigInts2 `map` (_ - 1)
        setneg1b = bigInts `map` mkNumbers
        setneg2b = bigInts3 `map` mkNumbers
        setpos1b = bigInts2 `map` mkNumbers
        setpos2b = bigInts4 `map` mkNumbers

        sets2 =
            setneg1 ++ setneg1b ++ setneg2 ++ setneg2b ++ List(zero) ++ setpos1 ++ setpos1b ++ setpos2 ++ setpos2b

        # The following is blocked by SI-8150
        # if (!isIffyB(x,y)) assert(x.## == y.##, "%x/%s != %x/%s from %s.## and %s.##".format(x.##, x.getClass, y.##, y.getClass, x, y))
        for set in sets2:
            for x in set:
                for y in set:
                    if (not isIffy(x, y)): assert(x == y, "%s/%s != %s/%s".format(x, x.getClass, y, y.getClass))
