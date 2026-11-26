inline def f(): Long = (1: Long)

inline def g(): Long =
    inline val x = f()
    x

inline def h(): Long = inline if g() > (0: Long): (1: Long) else: (0: Long)
@main def Test: Unit = assert(h() == (1: Long))
