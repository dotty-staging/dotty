trait Periods:
    val self: Context
    private val _self_ : {self} = self
    def atPhase(id: Int): Unit = println(s"atPhase: {id}")

class Phase(val id: Int)

trait Phases:
    val self: Context
    private val _self_ : {self} = self
    def atPhase(phase: Phase): Unit = _self_.atPhase(phase.id)

trait Context extends Phases, Periods

object Test extends Context:
    def main(args: Array[String]) = atPhase(new Phase(2))
