object Test:
    def main(args: Array[String]): Unit =
        traversable = 1 `to` 20 `map` (_.toString)

        def normalize(m: Map[Char, Iterable[String]]) =
            m.map:
                case (k, v): (k, v.toList)

        groupedFromView = traversable.view.groupBy(_(0))
        groupedFromStrict = traversable.groupBy(_(0))
        assert(normalize(groupedFromView) == normalize(groupedFromStrict))
