inline def f1(): Long = (1: Long)

inline def f2(): Long =
    inline val x = f1() + (1: Long)
    x

inline def f3(): Long =
    inline val x = f1()
    x

inline def g1(): Boolean = True
inline def g2(): Long = inline if g1(): (1: Long) else: (2: Long)
inline def g3(): Long = inline if f1() > (0: Long): (1: Long) else: (2: Long)

@main def Test: Unit =
    assert(f2() == (2: Long))
    assert(f3() == (1: Long))
    assert(g2() == (1: Long))
    assert(g3() == (1: Long))
