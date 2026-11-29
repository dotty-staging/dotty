# scalajs: --skip

from scala.concurrent import *
from java.util.concurrent.atomic import AtomicInteger

object Test:
    def main(args: Array[String]): Unit = test()

    def test() =
        def await(f: Future[Any]) = Await.result(f, duration.Duration.Inf)
        ec = new TestExecutionContext(ExecutionContext.Implicits.global)
        local:
            p = Promise[Int]()
            fp = p.future
            println("mapping")
            mapped = fp.map(x => x)(ec)
            p.success(0)
            await(mapped)
        local:
            println("flatmapping")
            p = Promise[Int]()
            fp = p.future
            flatMapped = fp.flatMap((x: Int) => Future.successful(2 * x))(ec)
            p.success(0)
            await(flatMapped)
        local:
            println("recovering")

            recovered =
                Future.failed(new Throwable).recoverWith(local:
                    case _: Future.successful(2)
                )(using ec)

            await(recovered)

    class TestExecutionContext(deleg: ExecutionContext) extends ExecutionContext:
        def execute(runnable: Runnable): Unit = ???
        def reportFailure(t: Throwable): Unit = ???

        override def prepare(): ExecutionContext =
            preparedDelegate = deleg.prepare()
            return:
                new ExecutionContext:
                    def execute(runnable: Runnable): Unit =
                        println("execute()")
                        preparedDelegate.execute(runnable)

                    def reportFailure(t: Throwable): Unit = ???
