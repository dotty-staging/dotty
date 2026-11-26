trait Animal

object Animal:
    def enumValues: Iterable[Animal] = Dog.values ++ Cat.values

enum Dog extends Animal:
    case GermanShepherd, Labrador, Boxer

enum Cat extends Animal:
    case PersianCat, Ragdoll, ScottishFold

object Test:
    from .Dog import *
    from .Cat import *

    def main(args: Array[String]): Unit =
        values = List(GermanShepherd, Labrador, Boxer, PersianCat, Ragdoll, ScottishFold)
        assert(Animal.enumValues == values)
