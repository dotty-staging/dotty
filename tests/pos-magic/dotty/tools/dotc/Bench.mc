# package dotty.tools
# package dotc
from core.Contexts import *
from reporting import Reporter
from io import AbstractFile
from scala.annotation.internal import sharable
from scala.compiletime import uninitialized

object Bench extends Driver:
    """ A main class for running compiler benchmarks. Can instantiate a given
        number of compilers and run each (sequentially) a given number of times
        on the same sources.
    """
    @sharable private var numRuns := 1
    @sharable private var numCompilers := 1
    @sharable private var waitAfter := -1
    @sharable private var curCompiler := 0
    @sharable private var times: Array[Int] := uninitialized

    override def doCompile(compiler: Compiler, files: List[AbstractFile])(using Context): Reporter =
        var reporter: Reporter := emptyReporter
        for i in 0 `until` numRuns:
            val curRun = curCompiler * numRuns + i
            val start = System.nanoTime()
            reporter := super.doCompile(compiler, files)
            times(curRun) := ((System.nanoTime - start) / 1000000).toInt
            println(s"time elapsed: {times(curRun)}ms")
            if ctx.settings.Xprompt.value or waitAfter == curRun + 1:
                print("hit <return> to continue >")
                System.`in`.read()
        reporter

    def extractNumArg(args: Array[String], name: String, default: Int = 1): (Int, Array[String]) =
        val pos = args `indexOf` name
        if (pos < 0): (default, args)
        else: (args(pos + 1).toInt, (args `take` pos) ++ (args `drop` (pos + 2)))

    def reportTimes() =
        val best = times.sorted
        val measured = numCompilers * numRuns / 3
        val avgBest = best.take(measured).sum / measured
        val avgLast = times.reverse.take(measured).sum / measured
        println(s"best out of {numCompilers * numRuns} runs: {best(0)}")
        println(s"average out of best {measured}: {avgBest}")
        println(s"average out of last {measured}: {avgLast}")

    override def process(args: Array[String]): Reporter =
        val (numCompilers, args1) = extractNumArg(args, "#compilers")
        val (numRuns, args2) = extractNumArg(args1, "#runs")
        val (waitAfter, args3) = extractNumArg(args2, "#wait-after", -1)
        self.numCompilers := numCompilers
        self.numRuns := numRuns
        self.waitAfter := waitAfter
        self.times := new Array[Int](numCompilers * numRuns)
        var reporter: Reporter := emptyReporter
        curCompiler := 0
        while curCompiler < numCompilers:
            reporter := super.process(args3)
            curCompiler += 1
        reportTimes()
        reporter
end Bench
