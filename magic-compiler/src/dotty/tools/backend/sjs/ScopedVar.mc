# package dotty.tools.backend.sjs
class ScopedVar[A <: AnyRef] #[private]# (init: A | Null):
    from .ScopedVar import Assignment
    private[ScopedVar] var value: A | Null := init

    def get: A =
        v = value
        assert(v != None, "Trying to read a ScopedVar that is not set in the current scope")
        v

    def `:=`(newValue: A): Assignment[A] = new Assignment(self, newValue)
    def unset: Assignment[A] = new Assignment(self, None)

object ScopedVar:
    def apply[A <: AnyRef](init: A): ScopedVar[A] = new ScopedVar[A](init)
    def apply[A <: AnyRef](): ScopedVar[A] = new ScopedVar[A](None)

    open class Assignment[T <: AnyRef] #[private[ScopedVar]]# (scVar: ScopedVar[T], value: T | Null):
        private[ScopedVar] def push(): AssignmentStackElement[T] =
            stack = new AssignmentStackElement(scVar, scVar.value)
            scVar.value := value
            stack

    private class AssignmentStackElement[T <: AnyRef](scVar: ScopedVar[T], oldValue: T | Null):
        private[ScopedVar] def pop(): Unit = scVar.value := oldValue

    def toValue[T <: AnyRef](scVar: ScopedVar[T]): T = scVar.get

    def withScopedVars[T](ass: *Assignment[?])(body: => T): T =
        stack = ass.map(_.push())
        try: body
        finally: stack.reverse.foreach(_.pop())

    class VarBox[A](var value: A)
