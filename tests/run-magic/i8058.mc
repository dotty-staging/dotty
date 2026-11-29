extension (x: Array[Char]):
    inline def swap(i: Int, j: Int): Unit =
        v = x(i)
        x(i) := x(j)
        x(j) := v

@main def Test =
    a = Array[Char]("A", "B")
    a.swap(0, 1)
    assert(a.toList == List[Char]("B", "A"))
