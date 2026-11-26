object Module:
    enum Foo:
        case Value
        case Parameterised(i: Int)

    from Foo export *

@main def Test =
    from .Module import *
    println(Module.Parameterised.apply(23))  # synthetic companion object is exported
    println(Module.Value)
