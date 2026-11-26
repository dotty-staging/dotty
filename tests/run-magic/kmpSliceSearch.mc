object Test:
    from scala.collection import SeqLike

    def slowSearch[A](xs: Seq[A], ys: Seq[A], start: Int = 0): Int =
        if (xs `startsWith` ys): start
        else if (xs.isEmpty): -1
        else: slowSearch(xs.tail, ys, start + 1)

    def bkwSlowSearch[A](xs: Seq[A], ys: Seq[A]) =
        i = slowSearch(xs.reverse, ys.reverse)
        if (i < 0): i else: xs.length - ys.length - i

    def main(args: Array[String]): Unit =
        rng = new scala.util.Random(java.lang.Integer.parseInt("kmp", 36))
        # Make sure we agree with naive implementation
        for h in Array(2, 5, 1000):
            for i in 0 `to` 100:
                for j in 0 `to` 10:
                    xs = (0 `to` j).map(_ => (rng.nextInt & 0x7FFFFFFF) % h)
                    xsa = xs.toArray
                    xsv = Vector() ++ xs
                    xsl = xs.toList
                    xss = Vector[Seq[Int]](xs, xsa.toIndexedSeq, xsv, xsl)
                    for k in 0 `to` 5:
                        ys = (0 `to` k).map(_ => (rng.nextInt & 0x7FFFFFFF) % h)
                        ysa = ys.toArray
                        ysv = Vector() ++ ys
                        ysl = ys.toList
                        yss = Vector[Seq[Int]](ys, ysa.toIndexedSeq, ysv, ysl)
                        fwd_slow = slowSearch(xs, ys)
                        bkw_slow = bkwSlowSearch(xs, ys)
                        fwd_fast = xss.flatMap(xs => yss.map(ys => xs.indexOfSlice(ys)))
                        bkw_fast = xss.flatMap(xs => yss.map(ys => xs.lastIndexOfSlice(ys)))
                        assert(fwd_fast.forall(_ == fwd_slow))
                        assert(bkw_fast.forall(_ == bkw_slow))

        # Check performance^Wcorrectness of common small test cases
        haystacks =
            List[Seq[Int]](
                Array(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15).toIndexedSeq,
                Vector(99, 2, 99, 99, 2, 99, 99, 99, 2, 99, 99, 99, 99, 2),
                List(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1),
                1 `to` 15
            )

        needles =
            List[Seq[Int]](
                Array(7, 8, 9, 10).toIndexedSeq,
                Vector(99, 99, 99),
                List(1, 1, 1, 1, 1, 2),
                5 `to` 9
            )

        (haystacks `zip` needles).foreach:
            case (hay, nee): println(s"{hay.indexOfSlice(nee, 2)} {hay.lastIndexOfSlice(nee, 13)}")
