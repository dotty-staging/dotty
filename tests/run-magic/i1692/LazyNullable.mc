class LazyNullable(a: => Int):
    lazy val l0 = a  # null out a
    private val b = "B"
    lazy val l1 = b  # null out b
    private val c = "C"
    lazy val l2 = c  # null out c
    private val d = "D"
    lazy val l3 = d + d  # null out d (Scalac require single use?)
    private val e = "E"

    lazy val l4 =
        try: e
        finally: ()
    # null out e

    private val eInf = "E"  # still nullable because private[this] is inferred
    lazy val l4Inf = eInf
    private val i = "I"

    # null out i even though the try needs stack stashing
    lazy val l5 =
        try: i
        except Exception as e: ()
