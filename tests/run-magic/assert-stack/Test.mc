# scalajs: --skip

object Test:
    def main(args: Array[String]): Unit =
        try: assert(False, "my message")
        except AssertionError as ae: printStack(ae)
        try: assert(False)
        except AssertionError as ae: printStack(ae)

    def printStack(ae: AssertionError): Unit =
        for elem in ae.getStackTrace().iterator.takeWhile(x => not (x.getMethodName == "main" and x.getLineNumber == -1)):
            println(elem)
        println()
