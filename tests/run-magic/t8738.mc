object Test:
    def check(a: Range, b: Range) = (a == b) == (a.toList == b.toList)

    def main(args: Array[String]): Unit =
        lo = -2 `to` 2
        hi = lo
        step = List(-6, -2, -1, 1, 2, 6)
        for i in lo:
            for j in hi:
                for n in step:
                    for k in lo:
                        for l in hi:
                            for m in step:
                                assert:
                                    check(i `until` j `by` n, k `until` l `by` m) and check(i `until` j `by` n, k `to` l `by` m) and check(i `to` j `by` n, k `until` l `by` m)
                                    and check(i `to` j `by` n, k `to` l `by` m)
