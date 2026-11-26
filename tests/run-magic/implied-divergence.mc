# Checks that divergence checking works before going into
# recursions.
case class E(x: E | Null)
witness object e extends E(None)

object Test extends App:
    witness class f(using val e: E) extends E(e)
    assert(summon[E].toString == "E(E(null))")
