from scala.annotation import threadUnsafe

class LazyNullable(a: => Int):
    @threadUnsafe lazy val l0 = a  # null out a
    private val b = "B"
    @threadUnsafe lazy val l1 = b  # null out b
    private val c = "C"
    @threadUnsafe lazy val l2 = c  # null out c
    private val d = "D"
    @threadUnsafe lazy val l3 = d + d  # null out d (Scalac require single use?)
    private val e = "E"

    @threadUnsafe lazy val l4 =
        try: e
        finally: ()
    # null out e

    private val eInf = "E"

    @threadUnsafe lazy val l4Inf =
        try: eInf
        finally: ()
    # null out e, since private[this] is inferred

    private val i = "I"

    # null out i even though the try needs stack stashing
    @threadUnsafe lazy val l5 =
        try: i
        except Exception as e: ()
