# scalajs: --skip

from scala.concurrent import Await
from scala.concurrent.ExecutionContext.Implicits import global
from scala.concurrent import Future
from scala.concurrent.duration import Duration

object Test:
    """ This test uses recursive calls to Future.flatMap to create arrays whose
        combined size is slightly greater than the JVM heap size. A previous
        implementation of Future.flatMap would retain references to each array,
        resulting in a speedy OutOfMemoryError. Now, each array should be freed soon
        after it is created and the test should complete without problems.
    """
    def main(args: Array[String]): Unit =
        def loop(i: Int, arraySize: Int): Future[Unit] =
            array = new Array[Byte](arraySize)
            Future.successful(i).flatMap: i =>
                if (i == 0): Future.successful(())
                else:
                    array.size  # Force closure to refer to array
                    loop(i - 1, arraySize)

        arraySize = 1000000
        tooManyArrays = (Runtime.getRuntime().totalMemory() / arraySize).toInt + 1
        Await.ready(loop(tooManyArrays, arraySize), Duration.Inf)
