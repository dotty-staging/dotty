object Test extends App:
    val x = None
    assert(not x.isInstanceOf[String])
    assert(not (x: AnyRef).isInstanceOf[String])
