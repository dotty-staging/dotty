# scalajs: --skip

from scala.concurrent import *
from .duration import *

object Test:
    witness val ec: scala.concurrent.ExecutionContext = scala.concurrent.ExecutionContext.global

    val thunkFuture: Future[() => String] =
        Future.successful(() => raise new RuntimeException("Whoops"))

    def shouldTerminate: Future[Unit] =
        thunkFuture.flatMap: thunk =>
            def fold() =
                var done := False
                while (not done):
                    println(s"done outside try: {done}")
                    try: thunk()
                    except Throwable:
                        println("setting done to true")
                        done := True
                        println(s"done in catch clause: {done}")

            Future(fold())

    def main(args: Array[String]): Unit =
        Await.result(shouldTerminate, Duration.Inf)
        println("done")
