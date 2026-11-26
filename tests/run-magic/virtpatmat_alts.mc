#[
 * filter: It would fail on the following input
]#
object Test extends App:
    match (True, True):
    case (True, True) | (False, False): 1
    match List(5):
    case 1 :: Nil | 2 :: Nil: println("FAILED")
    case ((4 | 5 | 6) as x) :: Nil: println("OK " + x)
    case 7 :: Nil: println("FAILED")
    case Nil: println("FAILED")
