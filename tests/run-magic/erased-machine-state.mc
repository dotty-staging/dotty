from .language.experimental import erasedDefinitions
from scala.annotation import implicitNotFound
sealed trait State
class On extends State
class Off extends State
@implicitNotFound("State must be Off") class IsOff[S <: State]

object IsOff:
    inline witness def given_IsOff_Off: IsOff[Off] = new IsOff[Off]()

@implicitNotFound("State must be On") class IsOn[S <: State]

object IsOn:
    inline witness def given_IsOn_On: IsOn[On] = new IsOn[On]()

class Machine[S <: State]:
    def turnOn(using isoff: IsOff[S]): Machine[On] =
        println("turnedOn")
        new Machine[On]

    def turnOff(using ison: IsOn[S]): Machine[Off] =
        println("turnedOff")
        new Machine[Off]

@main def Test =
    m = Machine[Off]()
    m1 = m.turnOn
    m2 = m1.turnOff
    m2.turnOn
# m1.turnOn
#          ^ error: State must be Off
# m2.turnOff
#           ^ error: State must be On
