trait Resolver:
    def resolve(label: String): Any

class ResolvingSelectable extends Selectable:
    def selectDynamic(label: String)(using r: Resolver): Any = r.resolve(label)

    def applyDynamic(label: String)(args: *Any)(using r: Resolver): Any =
        r.resolve(label).asInstanceOf[Any => Any].apply(args.head)

type Person = {_: ResolvingSelectable with:
    val name: String
    val age: Int
    def likes(other: String): Boolean
}

@main def Test =
    witness object given_Resolver extends Resolver:
        def resolve(label: String) =
            match label:
            case "name": "Emma"
            case "age": 8
            case "likes": (food: String) => food == "Cake"

    emma = ResolvingSelectable().asInstanceOf[Person]
    assert(emma.name == "Emma")
    assert(emma.age == 8)
    assert(emma.likes("Cake"))
