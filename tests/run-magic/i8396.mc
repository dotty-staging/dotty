trait Show[A]:
    def show(a: A): String = a.toString

object Prefix:
    type AbstractType
    type UpperBoundedType <: String
    type FullyBoundedType >: String <: String
    witness object A extends Show[AbstractType]()
    witness object B extends Show[UpperBoundedType]()
    witness object C extends Show[FullyBoundedType]()

@main def Test =
    summon[Show[Prefix.AbstractType]]
    summon[Show[Prefix.UpperBoundedType]]
    summon[Show[Prefix.FullyBoundedType]]
