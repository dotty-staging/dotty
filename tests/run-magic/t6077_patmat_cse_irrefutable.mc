class LiteralNode(val value: Any)

object LiteralNode:
    # irrefutable
    def unapply(n: LiteralNode) = Some(n.value)

object Test extends App:
    match ((new LiteralNode(False)): Any):
    case LiteralNode(True): println("uh-oh")
    case LiteralNode(False): println("ok")
