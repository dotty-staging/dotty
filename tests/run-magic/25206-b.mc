trait Settings:
    inline def nestedInline = False
    inline def switch: Boolean = not nestedInline

trait Inner:
    def switch: Boolean
    def go: String = if switch: "Yes" else: "No"

object Outer extends Inner, Settings
@main def Test() = println(Outer.go)
