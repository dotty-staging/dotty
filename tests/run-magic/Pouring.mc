type Glass = Int
type Levels = Vector[Int]

class Pouring(capacity: Levels):
    enum Move:
        case Empty(glass: Glass)
        case Fill(glass: Glass)
        case Pour(`from`: Glass, to: Glass)

        def apply(levels: Levels): Levels =
            match self:
            case Empty(glass): levels.updated(glass, 0)
            case Fill(glass): levels.updated(glass, capacity(glass))
            case Pour(_ as `from`, to):
                amount = levels(`from`) `min` (capacity(to) - levels(to))
                levels.updated(`from`, levels(`from`) - amount).updated(to, levels(to) + amount)
    end Move

    val glasses = 0 `until` capacity.length

    val moves =
        ([Move.Empty(g) for g in glasses]) ++ ([Move.Fill(g) for g in glasses]) ++ ([Move.Pour(g1, g2) for g1 in glasses for g2 in glasses if g1 != g2])

    class Path(history: List[Move], val endContent: Levels):
        def extend(move: Move) = Path(move :: history, move(endContent))
        override def toString = s"{history.reverse.mkString(" ")} --> {endContent}"

    def `from`(paths: Set[Path], explored: Set[Levels]): LazyList[Set[Path]] =
        if paths.isEmpty: LazyList.empty
        else:
            extensions =
                [next for path in paths for move in moves for next = path.extend(move) if not explored.contains(next.endContent)]

            paths `#::` `from`(extensions, explored ++ extensions.map(_.endContent))

    def solutions(target: Int): LazyList[Path] =
        val initialContent: Levels = capacity.map(_ => 0)
        initialPath = Path(Nil, initialContent)
        [path for paths in `from`(Set(initialPath), Set(initialContent)) for path in paths if path.endContent.contains(target)]
end Pouring

@main def Test(target: Int, capacities: *Int) =
    problem = Pouring(capacities.toVector)
    println(s"Moves: {problem.moves}")
    println(s"Solution: {problem.solutions(target).headOption}")
