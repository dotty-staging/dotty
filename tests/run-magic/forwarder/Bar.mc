trait Bar:
    def hi: Int = 1
    private def foo: Int = 1

    class Inner:
        val a = foo  # Force foo to be expanded by ExpandPrivate
