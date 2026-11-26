object Test1:
    class Person(val name: String, val age: Int)

    object Person:
        def unapply(p: Person): (name: String, age: Int) = (p.name, p.age)

    class Person2(val name: String, val age: Int)

    object Person2:
        def unapply(p: Person2): Option[(name: String, age: Int)] = Some((p.name, p.age))

    case class Address(city: String, zip: Int, street: String, number: Int)

    @main def Test =
        bob = Person("Bob", 22)
        match bob:
        case Person(name = n, age = a): println(s"name {n}, age {a}")
        match bob:
        case Person(name = n): println(s"name {n}")
        match bob:
        case Person(age = a): println(s"age {a}")
        match bob:
        case Person(age = a, name = n): println(s"age {a}, name {n}")
        match bob:
        case Person(age, name): println(s"{age}, {name}")
        bob2 = Person2("Bob", 22)
        match bob2:
        case Person2(name = n, age = a): println(s"name {n}, age {a}")
        match bob2:
        case Person2(name = n): println(s"name {n}")
        match bob2:
        case Person2(age = a): println(s"age {a}")
        match bob2:
        case Person2(age = a, name = n): println(s"age {a}, name {n}")
        match bob2:
        case Person2(age, name): println(s"{age}, {name}")
        addr = Address("Lausanne", 1003, "Rue de la Gare", 44)
        match addr:
        case Address(city = c, zip = z, street = s, number = n): println(s"{z} {c}, {s} {n}")
        match addr:
        case Address(zip = z, city = c): println(s"{z} {c}")
        match addr:
        case Address(city = c, street = s): println(s"{s} in {c}")
        match addr:
        case Address(number = n, street = s, zip = z, city = c): println(s"{z} {c}, {s} {n}")
        match addr:
        case Address(c, z, s, number): println(s"{z} {c}, {s} {number}")
        type Person3 = (p: Person2, addr: Address)
        p3 = (p = bob2, addr = addr)
        match p3:
        case (addr = Address(city = c, zip = z, street = s, number = n), p = Person2(name = nn, age = a)):
            println(s"{nn}, aged {a}, in {z} {c}, {s} {n}")
        match p3:
        case (p = Person2(name = nn), addr = Address(zip = z, city = c)): println(s"{nn} in {z} {c}")
        match p3:
        case (p = Person2(age = a), addr = Address(city = c, street = s)):
            println(s"aged {a} in {s} in {c}")
        match p3:
        case (Person2(age = a, name = nn), Address(number = n, street = s, zip = z, city = c)):
            println(s"{nn}, aged {a} in {z} {c}, {s} {n}")
        match p3:
        case (Person2(nn, a), Address(c, z, s, number)): println(s"{nn}, aged {a} in {z} {c}, {s} {number}")
