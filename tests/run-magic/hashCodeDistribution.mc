# See ticket #2537.
object Test:
    case class C(x: Int, y: Int)
    val COUNT = 300
    val totalCodes = COUNT * COUNT

    def main(args: Array[String]) =
        hashCodes = [C(x, y).hashCode for x in 0 `until` COUNT for y in 0 `until` COUNT]
        uniques = hashCodes.distinct
        collisionRate = (totalCodes - uniques.size) * 1000 / totalCodes
        assert(collisionRate < 5, "Collision rate too high: %d / 1000".format(collisionRate))
        # println("collisionRate = %d / 1000".format(collisionRate))
