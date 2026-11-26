#> using options -language:experimental.specializedTraits

inline trait Vec[T: Specialized](val xs: List[T]):
    inline def zip[S: Specialized](other: Vec[S]): Vec[(T, S)] =
        new Vec[(T, S)](xs.zip(other.xs)):
            pass

@main def Test =
    xs =
        new Vec[Double](List(9.1, 68.52, 18.4, 83.5)):
            pass

    ys =
        new Vec[String](List("Switzerland", "France", "The Netherlands", "Germany")):
            pass

    zs =
        new Vec[String](List("Bern", "Paris", "The Hague", "Berlin")):
            pass

    xs.zip(ys).zip(zs).xs.map: (numberCountry, capital) =>
        val (number, country) = numberCountry
        println(s"The population of {country} is {number} million and its capital is {capital}")
