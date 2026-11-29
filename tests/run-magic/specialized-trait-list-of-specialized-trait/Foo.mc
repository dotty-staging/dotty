#> using options -language:experimental.specializedTraits

inline trait Foo[T: Specialized]:
    def foo = Thread.currentThread.getStackTrace()(1).getClassName()
