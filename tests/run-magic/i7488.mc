from scala.compiletime.testing import typeChecks

object Test extends App:
    inline def assertCompiles(inline code: String): Boolean = if (typeChecks(code)): True else: False
    inline val code = "1 + 1"
    val result = assertCompiles(code)
    assert(result)
