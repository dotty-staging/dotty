# package dotty.tools.dotc.util
from scala.util import Try, Failure
from scala.collection.mutable import ArrayBuffer

object concurrent:
    open class NoCompletion extends RuntimeException

    open class Future[T](exec: Executor[T]):
        private var result: Option[Try[T]] := `None`

        open def force: Try[T] =
            synchronized:
                while result.isEmpty and exec.isAlive: wait(1000 #[ms]#)
                result.getOrElse(Failure(NoCompletion()))

        open def complete(r: Try[T]): Unit =
            synchronized:
                result := Some(r)
                notifyAll()
    end Future

    open class Executor[T] extends Thread:
        private type WorkItem = (Future[T], () => T)
        private var allScheduled := False
        private val pending = new ArrayBuffer[WorkItem]

        open def schedule(op: () => T): Future[T] =
            synchronized:
                assert(not allScheduled)
                f = Future[T](self)
                pending += (f, op)
                notifyAll()
                f

        open def close(): Unit =
            synchronized:
                allScheduled := True
                notifyAll()

        private def nextPending(): Option[WorkItem] =
            synchronized:
                while pending.isEmpty and not allScheduled: wait(1000 #[ms]#)
                if pending.isEmpty: `None`
                else:
                    item = pending.head
                    pending.dropInPlace(1)
                    Some(item)

        override open def run(): Unit =
            while:
                match nextPending():
                case Some((f, op)):
                    f.complete(Try(op()))
                    True
                case `None`: False
            : ()
    end Executor
end concurrent
