# package dotty.tools.dotc
# package core
from .Contexts import *
from .config.Printers import default, typr
from .dotty.tools.dotc.util import NoSourcePosition
from scala.compiletime import uninitialized

trait ConstraintRunInfo:
    val self: Run
    private val _self_ : {self} = self
    private var maxSize := 0
    private var maxConstraint: Constraint | Null := None

    open def recordConstraintSize(c: Constraint, size: Int): Unit =
        if (size > maxSize):
            maxSize := size
            maxConstraint := c

    open def printMaxConstraint()(using Context): Unit =
        if maxSize > 0:
            printer = if ctx.settings.YdetailedStats.value: default else: typr
            printer.println(s"max constraint size: {maxSize}")
            ctx.handleRecursive("printing max constraint of size", () => maxSize.toString):
                printer.println(s"max constraint = {maxConstraint.nn.show}")

    #[protected]# open def reset(): Unit = maxConstraint := None
