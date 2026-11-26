class A(a: Any)

object Test:
    def main(args: Array[String]): Unit = ()

    val x: Unit =
        object InVal extends A(local:
            new AnyRef  # okay
            o = new AnyRef  # nesting triggers a VerifyError.
            None
        )

        InVal
        ()
