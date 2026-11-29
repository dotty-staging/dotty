class A:
    def a(): TA =
        new TA:
            def tb(): TB =
                val fn: () => TB =
                    new Function0[TB]:
                        def apply(): TB =
                            new TB:
                                def chk() = println(getClass.getEnclosingMethod())

                fn()
