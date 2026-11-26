object Test extends App:
    locally:
        a = Array("1")
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array("1": Object)
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array(True)
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array(1: Short)
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array(1: Byte)
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array(1)
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array((1: Long))
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array((1.0: Float))
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array(1.0)
        a2 = Array(*a)
        assert(a `ne` a2)
    locally:
        a = Array(())
        a2 = Array(*a)
        assert(a `ne` a2)
