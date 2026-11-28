class Pouring(capacity: Vector[Int]):
    type Glass = Int
    type Content = Vector[Int]

    sealed trait Move:
        from .Move import *

        def apply(content: Content): Content =
            match self:
            case Empty(g): content.updated(g, 0)
            case Fill(g): content.updated(g, capacity(g))
            case Pour(_ as `from`, to):
                amount = content(`from`) `min` (capacity(to) - content(to))
                def adjust(s: Content, g: Glass, delta: Int) = s.updated(g, s(g) + delta)
                adjust(adjust(content, `from`, -amount), to, amount)

    object Move:
        case class Empty(glass: Glass) extends Move
        case class Fill(glass: Glass) extends Move
        case class Pour(`from`: Glass, to: Glass) extends Move

    val moves: Seq[Move] =
        glasses = 0 `until` capacity.length
        ([Move.Empty(g) for g in glasses]) ++ ([Move.Fill(g) for g in glasses]) ++ ([Move.Pour(g1, g2) for g1 in glasses for g2 in glasses if g1 != g2])

    class Path(history: List[Move], val endContent: Content):
        def extend(move: Move) = new Path(move :: history, move(endContent))
        override def toString = s"{history.reverse.mkString(" ")} --> {endContent}"

    val initialContent: Content = capacity.map(x => 0)
    val initialPath = new Path(Nil, initialContent)

    def `from`(paths: Set[Path], explored: Set[Content]): LazyList[Set[Path]] =
        if (paths.isEmpty): LazyList.empty
        else:
            extensions =
                [next for path in paths for move in moves for next = path.extend(move) if not explored.contains(next.endContent)]

            paths `#::` `from`(extensions, explored ++ extensions.map(_.endContent))

    def solutions(target: Int): LazyList[Path] =
        [path for paths in `from`(Set(initialPath), Set(initialContent)) for path in paths if path.endContent.contains(target)]

object Test extends App:
    val problem = new Pouring(Vector(4, 7))
    println(problem.moves)
    println(problem.solutions(6).head)
