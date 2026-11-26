# scalajs: --compliant-semantics

object Test:
    def monitor(x: AnyRef): Unit =
        x.synchronized(())
        ()

    def check(x: => Any) =
        try:
            x
            sys.error("failed to throw NPE")
        except NullPointerException: ()

    def main(args: Array[String]): Unit = check(monitor(None))
