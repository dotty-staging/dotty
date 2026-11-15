# package dotty.tools
# package dotc
# package util
from scala.annotation.internal import sharable
from core.Contexts import *
from collection import mutable

@sharable object Stats:
    # when false, Stats.record and Stats.trackTime are elided.
    inline val enabled = False
    # set to true if only `trackTime` should be recorded by default
    inline val timerOnly = False
    var monitored: Boolean := False
    @volatile private var stack: List[String] := Nil
    val hits: mutable.Map[String, Int] = mutable.Map.empty[String, Int].withDefaultValue(0)

    inline def record(inline fn: String, inline n: Int = 1, inline skip: Boolean = timerOnly): Unit =
        if (enabled and not skip): doRecord(fn, n)

    def doRecord(fn: String, n: Int) =
        if (monitored):
            val name = if (fn.startsWith("member-")): "member" else: fn
            hits(name) += n

    def doRecordSize(fn: String, coll: scala.collection.Iterable[?]): {coll} =
        doRecord(fn, coll.size)
        coll

    inline def trackTime[T](fn: String)(inline op: T): T = if (enabled): doTrackTime(fn)(op) else: op

    def doTrackTime[T](fn: String)(op: => T): T =
        if (monitored):
            val start = System.nanoTime
            try: op
            finally: record(fn, ((System.nanoTime - start) / 1000).toInt, skip = False)
        else: op

    inline val GroupChar = "/"

    private def aggregate(): Unit =
        """ Aggregate all counts of all keys with a common prefix, followed by `:`"""
        val groups = hits.keys.filter(_.contains(GroupChar)).groupBy(_.takeWhile(_ != GroupChar))
        for (prefix, names) in groups:
            for name in names: hits(s"Total {prefix}") += hits(name)

    def maybeMonitored[T](op: => T)(using Context): T =
        if ctx.settings.YdetailedStats.value:
            monitored := True
            try: op
            finally:
                if hits.nonEmpty:
                    aggregate()
                    println()
                    println:
                        hits.toList.sortBy(_._2).map:
                            case (x, y): s"{x} -> {y}"
                        `mkString` "\n"
                    hits.clear()
        else: op
