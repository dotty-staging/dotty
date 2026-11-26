# scalajs: --skip

object Days extends Enumeration:
    type Day = DayValue
    val Mon = new DayValue
    val Tue = new DayValue
    val Wed = new DayValue
    val Thu = new DayValue
    val Fri = new DayValue
    val Sat = new DayValue
    val Sun = new DayValue
    # DayValue

    #[protected]# class DayValue extends Val:
        def isWeekday: Boolean =
            match self:
            case Sun: False
            case Sat: False
            case _: True

object Test extends App:
    def dayElementsShouldBeNamed(): List[String] = Days.values.toList.sorted.map(x => x.toString)

    def nameOfMon(): String =
        from .Days import *
        val d: Day = Mon
        d.toString

    def nameOfTue(): String =
        from .Days import *
        val d: Day = Tue
        d.toString

    println(dayElementsShouldBeNamed())
    println(nameOfMon())
    println(nameOfTue())
    println(nameOfMon())
