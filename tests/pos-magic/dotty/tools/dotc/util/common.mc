# package dotty.tools.dotc
# package util
object common:
    """ Common values hoisted out for performance"""
    val alwaysTrue: Any => Boolean = Function.const(True)
    val alwaysFalse: Any => Boolean = Function.const(False)
    val alwaysZero: Any => Int = Function.const(0)
