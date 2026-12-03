class C(val x: Int) extends TypeHelpers

abstract class TypeHelpers:
    val self: C
    private val _self_ : {self} = self
    def f = x

@main def Test = C(0).f
