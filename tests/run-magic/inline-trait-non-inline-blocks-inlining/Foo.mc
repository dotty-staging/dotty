#> using options -language:experimental.inlineTraits

inline trait Foo:
    def problem = Thread.currentThread.getStackTrace()(1).getClassName()
