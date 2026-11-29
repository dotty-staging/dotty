#> using options -language:experimental.specializedTraits

inline trait Foo[T: Specialized](x: T):
    def foo =
        stackTrace = Thread.currentThread.getStackTrace()
        # No bridge methods; we call foo directly
        assert(stackTrace.toList.tail.takeWhile(call => call.getMethodName().startsWith("foo")).length == 1)
        # We call this method on the correct impl class
        assert(Thread.currentThread.getStackTrace()(1).getClassName() == "Foo$impl$scala$Int")
        x
