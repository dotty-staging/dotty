# test "foo = expr" clauses in for comprehensions

import scala.List as L

object Test:
    # redefine some symbols to make it extra hard
    class List
    class Tuple2
    def List[A](`as`: *A) = 5

    def firstDigit(x: Int): Int =
        match x:
        case 0: 0
        case _ if (x < 0): firstDigit(-x)
        case _ if (x < 10): x
        case _: firstDigit(x / 10)

    local:
        # a basic test case

        input = L.range(0, 20)
        oddFirstTimesTwo = [x * 2 for x in input for xf = firstDigit(x) if xf % 2 == 1]
        println(oddFirstTimesTwo)
    local:
        # a test case with patterns

        input = L.range(0, 20)

        oddFirstTimesTwo =
            [a + b for x in input for xf = firstDigit(x) for yf = x - firstDigit(x) / 10 for (a, b) = (xf - yf, xf + yf) if xf % 2 == 1]

        println(oddFirstTimesTwo)
    local:
        # make sure it works on non-Ls

        #   val input: Queue = Queue.Empty[int].incl(L.range(0,20))
        input = L.range(0, 20).iterator
        oddFirstTimesTwo = [x * 2 for x in input for xf = firstDigit(x) if xf % 2 == 1]
        println(oddFirstTimesTwo.toList)
    local:
        # yield the computed value

        input = L.range(0, 20)
        oddFirstTimesTwo = [xf * 2 for x in input for xf = firstDigit(x) if xf % 2 == 1]
        println(oddFirstTimesTwo)
    local:
        # make sure the function is only called once
        var count: Int := 0

        def fdct(x: Int) =
            count += 1
            firstDigit(x)

        input = L.range(0, 20)
        [xf for x in input for xf = fdct(x) if xf % 2 == 1]
        println("called " + count + " times")
    def main(args: Array[String]): Unit = ()
