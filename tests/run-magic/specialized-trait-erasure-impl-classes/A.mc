#> using options -language:experimental.specializedTraits

inline trait A[T: Specialized]:
    def foo = Thread.currentThread.getStackTrace()(1).getClassName()
