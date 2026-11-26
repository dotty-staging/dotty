from .NamedTuple import *
type Person = (name: String, age: Int)
val bob = ((name = "Bob", age = 33): (name: String, age: Int))
val person2: (name: String, age: Int) = bob
type Uni = (uni: Double)
val uni = (uni = 1.0)
val _ = uni
type AddressInfo = (city: String, zipCode: Int)
val addr = (city = "Lausanne", zipCode = 1003)
val _ = addr
type CombinedInfo = NamedTuple.Concat[Person, AddressInfo]
val bobWithAddr = bob ++ addr
val _ = bobWithAddr
val _ = bob ++ addr

@main def Test =
    println(bob)
    println(bob.age)
    println(person2.name)
    println(bobWithAddr)
    match bob:
    case (name = "Bob", age = _) as p: println(p.age)
    match bob:
    case (name = "Bob", age = age) as p: assert(age == 33)
    match bob:
    case (name = "Peter", age = _) as p: println(p.age)
    case (name = "Bob", age = 0) as p: println(p.age)
    case _: println("no match")
    x = bob.age
    assert(x == 33)
    val y: (String, Int) = bob.toTuple
    def ageOf(person: Person) = person.age
    assert(ageOf(bob) == 33)
    assert(ageOf((name = "anon", age = 22)) == 22)
    assert(ageOf(("anon", 11)) == 11)
    persons = List(bob, (name = "Bill", age = 40), (name = "Lucy", age = 45))
    for p in persons:
        for q in persons:
            if p.age < q.age: println(s"{p.name} is younger than {q.name}")

    #persons.select(_.age, _.name)
    #persons.join(addresses).withCommon(_.name)

    def minMax(elems: *Int): (min: Int, max: Int) =
        var min := elems(0)
        var max := elems(0)
        for elem in elems:
            if elem < min: min := elem
            if elem > max: max := elem
        (min = min, max = max)

    mm = minMax(1, 3, 400, -3, 10)
    assert(mm.min == -3)
    assert(mm.max == 400)
    name1 = bob(0)
    age1 = bob(1)
    val _ = name1
    val _ = age1
    bobS = bob.reverse
    val _ = bobS
    val _ = bobS

    silly =
        match bob:
        case (name, age): name.length + age

    assert(silly == 36)

    minors =
        persons.filter:
            case (age = a): a < 18
            case _: False

    assert(minors.isEmpty)
    match bob:
    case (age = 33, name = "Bob") as bob1:
        val x: Person = bob1  # bob1 still has type Person with the unswapped elements
    case _: assert(False)
    addr2 = (city = "Pully", zipCode = 1009)
    addr3 = addr.zip(addr2)
    addr4 = addr3.zip("Preverenges", 1028)
    println(addr4)
    val reducer: (map: Person => Int, reduce: (Int, Int) => Int) = (map = _.age, reduce = _ + _)

    extension [T](xs: List[T]):
        def mapReduce[U](reducer: (map: T => U, reduce: (U, U) => U)): U =
            xs.map(reducer.map).reduce(reducer.reduce)

    totalAge = persons.mapReduce(reducer)
    println(totalAge)
    inline def namesOf[T <: AnyNamedTuple](t: T): Names[T] = compiletime.constValueTuple[Names[T]]
    namesEmpty = namesOf(NamedTuple.Empty)
    namesBob = namesOf(bob)
    val namesEmpty2: EmptyTuple = namesEmpty
    val namesBob2: ({"name"}, {"age"}) = namesBob
    println(namesEmpty)
    println(namesBob)

# testing conversions
object Conv:
    val p: (String, Int) = bob
    def f22(x: (String, Int)) = x._1
    def f22(x: String) = x
    f22(bob)

object SingletonExpectedTypes:
    # original code from issue https://github.com/scala/scala3/issues/20267
    type TripleSingle = ({"Lausanne"}, {1000}, {140000})
    type CitySingle = (name: {"Lausanne"}, zip: {1000}, pop: {140000})

    def test =
        val tripleSingle: TripleSingle = ("Lausanne", 1000, 140000)  # OK
        val citySingle: CitySingle = (name = "Lausanne", zip = 1000, pop = 140000)  # error
