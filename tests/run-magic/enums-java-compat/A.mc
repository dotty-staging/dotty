enum A extends JEnum[A]:
    case MONDAY, TUESDAY, SATURDAY
    case Stuff
    # case Someday(x: String) // uncommenting this line will prevent `object A` from compiling
    def report = "Reported"

object A extends JEnumCompanion[A]
