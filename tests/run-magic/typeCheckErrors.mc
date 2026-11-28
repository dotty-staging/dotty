from scala.compiletime.testing import *
transparent inline def compileError(inline expr: String): Unit = println(typeCheckErrors(expr))
@main def Test = compileError("compileError(\"1\" * 2).check(\"\")")
