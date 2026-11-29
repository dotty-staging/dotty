sealed trait KrafsDescription

class NotWorkingEnum extends Enumeration:
    type ExtendedValue = Value & KrafsDescription

    def Enum(inDescription: String): ExtendedValue =
        class _anonymous_ extends Val(nextId), KrafsDescription
        _anonymous_()

class WorkingEnum extends Enumeration:
    type ExtendedValue = Value

    def Enum(inDescription: String): ExtendedValue =
        new Val(nextId):
            pass

object NotWorkingTab extends NotWorkingEnum:
    val a = Enum("A")
    val b = Enum("B")

object WorkingTab extends WorkingEnum:
    val a = Enum("A")
    val b = Enum("B")

object Test extends App:
    testGris()
    testWorking()

    def testGris(): Unit =
        pipp = NotWorkingTab.b
        match pipp:
        case NotWorkingTab.a: ???
        case NotWorkingTab.b: ()
        case _: ???

    def testWorking(): Unit =
        stuff = WorkingTab.a
        match stuff:
        case WorkingTab.a: ()
        case WorkingTab.b: ???
        case _: ???
