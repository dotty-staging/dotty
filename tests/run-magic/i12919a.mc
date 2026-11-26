from scala.deriving import Mirror
case class Standalone(i: Int)
object Standalone
case class WithCompanionCaseClass(i: Int)
case object WithCompanionCaseClass

@main def Test: Unit =
    mStandalone = summon[Mirror.ProductOf[Standalone]]
    assert(mStandalone `eq` Standalone)  # the companion object is the mirror for the case class
    mWithCompanion = summon[Mirror.ProductOf[WithCompanionCaseClass]]
    assert(mWithCompanion `ne` WithCompanionCaseClass)  # A case object can not be the mirror of a companion case class.
    mWithCompanionCaseObject = summon[Mirror.ProductOf[{WithCompanionCaseClass}]]
    assert(mWithCompanionCaseObject `eq` WithCompanionCaseClass)  # A case object is its own mirror.
