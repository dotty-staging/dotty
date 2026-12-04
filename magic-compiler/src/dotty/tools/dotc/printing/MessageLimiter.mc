# package dotty.tools
# package dotc
# package printing
from .core import *
from .Contexts import *
from .util import Property
from .Texts import Text

abstract class MessageLimiter:
    #[protected]# open def recurseLimit = 100
    #[protected]# var recurseCount: Int := 0
    open def register(str: String): Unit = ()
    #[protected]# open def recursionLimitExceeded()(using Context): Unit = ()

    def controlled(op: => Text)(using Context): Text =
        if recurseCount < recurseLimit:
            try:
                recurseCount += 1
                op
            finally: recurseCount -= 1
        else:
            recursionLimitExceeded()
            "..."

object MessageLimiter extends Property.Key[MessageLimiter]:
    open class Default extends MessageLimiter:
        override open def recursionLimitExceeded()(using Context): Unit =
            if ctx.debug:
                report.warning("Exceeded recursion depth attempting to print.")
                Thread.dumpStack()

    open class Summarize(depth: Int) extends MessageLimiter:
        override open val recurseLimit = recurseCount + depth
        override open def recursionLimitExceeded()(using Context): Unit = ()

    open class Error extends MessageLimiter:
        private val initialRecurseLimit = 50
        private val sizeLimit = 10000
        private var textLength: Int := 0
        override open def register(str: String): Unit = textLength += str.length

        override open def recurseLimit =
            val freeFraction: Double = ((sizeLimit - textLength) `max` 0).toDouble / sizeLimit
            # 10'000 -     0 / 10'0000 = 100% free
            # 10'000 -   200 / 10'0000 =  98% free * 50 = 49
            # 10'000 - 1'000 / 10'0000 =  90% free * 50 = 45
            # 10'000 - 2'000 / 10'0000 =  80% free * 50 = 40
            # every 200 characters consumes a "recurseCount"
            # which, additionally, is lowered from 100 to 50 here
            (initialRecurseLimit * freeFraction).toInt
