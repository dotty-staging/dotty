object Test:
    def bar(s: String) = s
    val o: Option[Null] = `None`

    def nullReference: Unit =
        val a: Null = o.get
        bar(a)  # Was: VerifyError under GenICode

    def literal: Unit =
        val a: Null = None
        bar(a)

    def expectedUnitInABranch(b: Boolean): Boolean =
        """ Check SI-8330 for details"""
        if (b):
            x = 12
            ()
        else:
            # here expected type is (unboxed) Unit
            None
        True

    def main(args: Array[String]): Unit =
        try: nullReference
        except NoSuchElementException: ()
        literal
        expectedUnitInABranch(True)  # Was: VerifyError under GenICode
