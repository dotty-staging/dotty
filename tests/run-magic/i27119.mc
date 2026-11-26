from .language.experimental import genericNumberLiterals

@main def Test: Unit =
    val n: Long = 0xffffffff
    assert(n > 0)
