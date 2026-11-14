# package dotty.tools.dotc
# package core
from Contexts import *
from config.Printers import default, typr
import dotty.tools.dotc.util.NoSourcePosition
import scala.compiletime.uninitialized

trait ConstraintRunInfo:
    val self: Run
    private val _self_ : {self} = self
    private var maxSize := 0
    private var maxConstraint: Constraint | Null := None

    def recordConstraintSize(c: Constraint, size: Int): Unit =
        if (size > maxSize):
            maxSize := size
            maxConstraint := c

    def printMaxConstraint()(using Context): Unit =
        if maxSize > 0:
            val printer = if ctx.settings.YdetailedStats.value: default else: typr
            printer.println(s"max constraint size: {maxSize}")
            ctx.handleRecursive("printing max constraint of size", () => maxSize.toString):
                printer.println(s"max constraint = {maxConstraint.nn.show}")

    #[protected]# def reset(): Unit = maxConstraint := None
