# https://github.com/scala/scala3/issues/14582
@main def Test() =
    map = Map(("a", 1), ("b", 2))
    mapView = map.view
    optionMapView = Some(mapView)
    val listOfTuples: List[(String, String)] = List(("c", "d"), ("e", "f"))
    mapViewWithDefault = optionMapView.getOrElse(Map())
    result = mapViewWithDefault ++ listOfTuples
    result.toSeq
