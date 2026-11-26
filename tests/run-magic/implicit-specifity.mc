from .language import `3.7`
case class Show[T](i: Int)

object Show:
    def apply[T](using st: Show[T]): Int = st.i
    witness val showInt: Show[Int] = new Show[Int](0)
    witness def fallback[T]: Show[T] = new Show[T](1)

class Generic

object Generic:
    witness val gen: Generic = new Generic
    witness def showGen[T](using Generic): Show[T] = new Show[T](2)

class Generic2

object Generic2:
    opaque type HiPriority = AnyRef
    witness def showGen[T]: Show[T] & HiPriority = new Show[T](2).asInstanceOf

class SubGen extends Generic

object SubGen:
    witness object given_SubGen extends SubGen()

object Contextual:
    trait Context
    witness object ctx extends Context()
    witness def showGen[T](using Generic): Show[T] = new Show[T](2)
    witness def showGen[T](using Generic, Context): Show[T] = new Show[T](3)
    witness def showGen[T](using SubGen): Show[T] = new Show[T](4)

object Test extends App:
    assert(Show[Int] == 0)
    assert(Show[String] == 1)
    assert(Show[Generic] == 1)  # showGen loses against fallback due to longer argument list
    assert(Show[Generic2] == 1)  # ... and the opaque type intersection trick no longer works with new resolution rules.
