#> using options -language:experimental.inlineTraits

inline trait Foo:
    open def problem = Thread.currentThread.getStackTrace()(1).getClassName()
