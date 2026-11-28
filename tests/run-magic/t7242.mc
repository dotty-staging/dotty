class CrashTest:
    def foo = ()

    trait CrashTestTable:
        def cols = foo

    # This was leading to a class between the mixed in
    # outer accessor and the outer accessor of this object.
    object CrashTestTable extends CrashTestTable:
        foo
        cols

class CrashTest1:
    def foo = ()

    class CrashTestTable:
        def cols = foo

    object CrashTestTable extends CrashTestTable:
        foo
        cols

class CrashTest2:
    def foo = ()

    trait CrashTestTable:
        def cols = foo

    object Obj extends CrashTestTable:
        foo
        cols

class CrashTest3:
    def foo = ()

    def meth(): Unit =
        trait CrashTestTable:
            def cols = foo

        object Obj extends CrashTestTable:
            foo
            cols

        Obj

object Test extends App:
    local:
        c = new CrashTest
        c.CrashTestTable
    local:
        c = new CrashTest1
        c.CrashTestTable
    local:
        c = new CrashTest2
        c.Obj
    local:
        c = new CrashTest3
        c.meth()
