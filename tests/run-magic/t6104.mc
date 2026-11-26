class A:
    private val Self: {self} = self
    val ok = "ok"
    match self:
    case Self as me: println(me.ok)

object Test extends A, App
