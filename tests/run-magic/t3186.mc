object Dist1 extends Enumeration:
    val Mile = Value
    val Foot = Value
    val Inch = Value

object Dist2 extends Enumeration:
    val Kilometer = Value
    val Millimeter = Value
    val Parsec = Value

object Test extends App:
    println(Dist1.Mile == Dist2.Kilometer)
