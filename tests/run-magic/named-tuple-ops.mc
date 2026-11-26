#> using options -source future
from scala.compiletime import asMatchable
from scala.collection.immutable import ListMap, SeqMap
type City = (name: String, zip: Int, pop: Int)
type Raw = (String, Int, Int)
type Coord = (x: Double, y: Double)
type Labels = (x: String, y: String)

@main def Test =
    val city: City = (name = "Lausanne", zip = 1000, pop = 140000)
    val coord: Coord = (x = 1.0, y = 0.0)
    val labels: Labels = (x = "west", y = "north")
    val size: {3} = city.size
    assert(city.size == 3)
    val zip: Int = city(1)
    assert(zip == 1000)
    val name: String = city.head
    assert(name == "Lausanne")
    val zip_pop: (zip: Int, pop: Int) = city.tail
    val (_: Int, _: Int) = zip_pop
    assert(zip_pop == (zip = 1000, pop = 140000))
    cinit = city.init
    val _ = cinit
    assert(cinit == (name = "Lausanne", zip = 1000))
    val ctake1: (name: String) = city.take(1)
    assert(ctake1 == (name = "Lausanne"))
    cdrop1 = city.drop(1)
    val _ = cdrop1
    assert(cdrop1 == zip_pop)
    cdrop3 = city.drop(3)
    val _ = cdrop3
    assert(cdrop3 == NamedTuple.Empty)
    cdrop4 = city.drop(4)
    val _ = cdrop4
    assert(cdrop4 == NamedTuple.Empty)
    csplit = city.splitAt(1)
    val _ = csplit
    assert(csplit == ((name = "Lausanne"), zip_pop))
    city_coord = city ++ coord
    val _ = city_coord
    val _ = city_coord
    assert(city_coord == (name = "Lausanne", zip = 1000, pop = 140000, x = 1.0, y = 0.0))

    type IntToString[X] = match X:
        case Int: String
        case _: X

    intToString =
        [X] =>
            (x: X) =>
                match x.asMatchable:
                case (x: Int): x.toString
                case x: x

    citymap = city.map[IntToString](intToString.asInstanceOf)
    val _ = citymap
    assert(citymap == (name = "Lausanne", zip = "1000", pop = "140000"))
    cityreverse = city.reverse
    val _ = cityreverse
    assert(cityreverse == (pop = 140000, zip = 1000, name = "Lausanne"))
    zipped = coord.zip(labels)
    val _ = zipped
    val (x3, y3) = zipped
    val _ = x3
    assert(zipped == (x = (1.0, "west"), y = (0.0, "north")))
    zippedRaw = ((1.0, "west"), (0.0, "north"))
    val (x1: (Double, String), x2: (Double, String)) = zippedRaw
    cityFields = city.toList
    val _ = cityFields
    assert(cityFields == List("Lausanne", 1000, 140000))
    cityArr = city.toArray
    assert(cityArr.sameElements(Array("Lausanne", 1000, 140000)))
    cityMap = city.toSeqMap
    val _ = cityMap
    assert(cityMap == ListMap(("name", "Lausanne"), ("zip", 1000), ("pop", 140000)))
