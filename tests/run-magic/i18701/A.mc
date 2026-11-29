class A:
    def a(): TA =
        new TA:
            def tb(): TB =
                val fn: () => TB =
                    () =>
                        new TB:
                            def chk() = println(getClass.getEnclosingMethod())

                fn()
