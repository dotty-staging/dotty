from .NamedTuple import toTuple
type Person = (x0: Int, x1: Int, x2: Int, x3: Int, x4: Int, x5: Int, x6: Int, x7: Int, x8: Int, x9: Int, name: String, y1: Int, age: Int, y2: Int, z0: Int, z1: Int, z2: Int, z3: Int, z4: Int, z5: Int, z6: Int, z7: Int, z8: Int, z9: Int)

val bob =
    (x0 = 0, x1 = 0, x2 = 0, x3 = 0, x4 = 0, x5 = 0, x6 = 0, x7 = 0, x8 = 0, x9 = 0, name = "Bob", y1 = 0, age = 33, y2 = 0, z0 = 0, z1 = 0, z2 = 0, z3 = 0, z4 = 0, z5 = 0, z6 = 0, z7 = 0, z8 = 0, z9 = 0)

val person2: Person = bob
type AddressInfo = (city: String, zip: Int)
val addr = (city = "Lausanne", zip = 1003)
type CombinedInfo = NamedTuple.Concat[Person, AddressInfo]
val bobWithAddr = bob ++ addr
val _ = bobWithAddr
val _ = bob ++ addr

@main def Test =
    assert(bob.name == "Bob")
    assert(bob.age == 33)
    match bob:
    case (name = "Bob", age = a) as p:
        x = p
        println(x)
        assert(p.age == 33)
        assert(a == 33)
    case _: assert(False)
    match bob:
    case (name = "Peter", age = _) as p: assert(False)
    case (name = "Bob", age = 0) as p: assert(False)
    case _: ()
    match bob:
    case (x0 = 0, x1 = 0, x2 = 0, x3 = 0, x4 = 0, x5 = 0, x6 = 0, x7 = 0, x8 = 0, x9 = 0, name = "Bob", y1 = 0, age = 33, y2 = 0, z0 = 0, z1 = 0, z2 = 0, z3 = 0, z4 = 0, z5 = 0, z6 = 0, z7 = 0, z8 = 0, z9 = 0) as b:  # !!! spurious unreachable case warning
        println(bob)
        println(b)
    case _: assert(False)
    x = bob.age
    assert(x == 33)

    val y: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, String, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) =
        bob.toTuple

    def ageOf(person: Person) = person.age
    assert(ageOf(bob) == 33)

    persons =
        List(
            bob,
            (x0 = 0, x1 = 0, x2 = 0, x3 = 0, x4 = 0, x5 = 0, x6 = 0, x7 = 0, x8 = 0, x9 = 0, name = "Bill", y1 = 0, age = 40, y2 = 0, z0 = 0, z1 = 0, z2 = 0, z3 = 0, z4 = 0, z5 = 0, z6 = 0, z7 = 0, z8 = 0, z9 = 0),
            (x0 = 0, x1 = 0, x2 = 0, x3 = 0, x4 = 0, x5 = 0, x6 = 0, x7 = 0, x8 = 0, x9 = 0, name = "Lucy", y1 = 0, age = 45, y2 = 0, z0 = 0, z1 = 0, z2 = 0, z3 = 0, z4 = 0, z5 = 0, z6 = 0, z7 = 0, z8 = 0, z9 = 0)
        )

    for p in persons:
        for q in persons:
            if p.age < q.age: println(s"{p.name} is younger than {q.name}")
    name1 = bob(10)
    age1 = bob(12)

    minors =
        persons.filter:
            case (age = a): a < 18
            case _: False

    assert(minors.isEmpty)
    match bob:
    case (age = 33, name = "Bob") as bob1:
        val x: Person = bob1  # bob1 still has type Person with the unswapped elements
    case _: assert(False)
