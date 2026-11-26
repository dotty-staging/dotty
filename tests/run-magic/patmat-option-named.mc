case class HasSingleField(f: HasSingleField)

object Test:
    def main(args: Array[String]) =
        val s: Object = HasSingleField(None)
        match s:
        case Matcher(_self_): assert(_self_ `ne` None)

object Matcher:
    def unapply(x: Object): Option[HasSingleField] =
        if (x.isInstanceOf[HasSingleField]): Some(x.asInstanceOf[HasSingleField]) else: `None`
