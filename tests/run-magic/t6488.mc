# scalajs: --skip

from scala.sys.process import *
from scala.util import Try
from scala.util.Properties import javaHome, javaClassPath
from java.io import File, IOException
from java.util.concurrent import CountDownLatch
from java.util.concurrent.TimeUnit import *
from java.util.concurrent.atomic import *

object Test:
    #[
    // Program that prints "Success" if the command was successfully run then destroyed
    // It will silently pass if the command "/bin/ls" does not exist
    // It will fail due to the uncatchable exception in t6488 race condition,
    // i.e., if any uncaught exceptions on spawned threads are printed.
    def main(args: Array[String]) {
      try Process("/bin/ls").run(ProcessLogger { _ => () }).destroy
      catch { case _ => () }
      println("Success")
    }
    ]#

    # Show that no uncaught exceptions are thrown on spawned I/O threads
    # when the process is destroyed.  The default handler will print
    # stack traces in the failing case.
    def main(args: Array[String]): Unit = if (args.nonEmpty and args(0) == "data"): data() else: test()  # args(0) == "jvm"

    # fork the data spewer, wait for input, then destroy the process
    def test(): Unit =
        # todo signal test runner that test is skipped
        f =  # innocuous
            new File(javaHome, "bin").listFiles.sorted `filter` (_.getName `startsWith` "java") `find` (_.canExecute) `getOrElse` new File("/bin/ls")

        #Process(f.getAbsolutePath).run(ProcessLogger { _ => () }).destroy
        reading = new CountDownLatch(1)
        count = new AtomicInteger
        def counted = count.get
        command = s"{f.getAbsolutePath} -classpath {javaClassPath} Test data"
        Try:
            Process(command) `run` ProcessLogger: (s: String) =>
                #Console println s"[[$s]]"     // java help
                count.getAndIncrement
                reading.countDown
                Thread.yield()
        `foreach` local:
            (p: Process) =>
                ok = reading.await(10, SECONDS)
                if (not ok): Console `println` "Timed out waiting for process output!"
                p.destroy()
        #Console println s"Read count $counted lines"

    # spew something
    def data(): Unit =
        def filler = "." * 100
        for i in 1 `to` 1000: Console `println` s"Outputting data line {i} {filler}"
