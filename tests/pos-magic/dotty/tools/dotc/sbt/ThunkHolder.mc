# package dotty.tools
# package dotc
# package sbt
from scala.annotation import tailrec
from scala.collection.mutable import ListBuffer
from xsbti import api

private[sbt] trait ThunkHolder:
    """ Create and hold thunks. A thunk is a (potentially) unevaluated value
        that may be evaluated once.
    """
    private val thunks = new ListBuffer[api.Lazy[?]]

    @tailrec #[protected]# def forceThunks(): Unit =
        """ Force all unevaluated thunks to prevent space leaks."""
        if (not thunks.isEmpty):
            val toForce = thunks.toList
            thunks.clear()
            toForce.foreach(_.get())
            # Forcing thunks may create new thunks
            forceThunks()

    def lzy[T <: AnyRef](t: => T): api.Lazy[T] =
        """ Store the by-name parameter `s` in a `Lazy` container without evaluating it.
            It will be forced by the next call to `forceThunks()`
        """
        val l = api.SafeLazy.apply(() => t).nn
        thunks += l
        l
