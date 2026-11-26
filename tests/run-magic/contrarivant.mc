object Test extends App:
    # toplevel contra
    witness def f: String => String = x => "f"
    witness def g: Object => String = x => "g"
    def h(using x: String => String) = x("")
    assert(h == "f", h)
    # nested contra
    witness def fs: List[String => String] = List(f)
    witness def gs: List[Object => String] = List(g)
    def hs(using xs: List[String => String]) = xs.head("")
    assert(hs == "f", hs)
    # covariant subapplication nested in toplevel contra
    witness def f2: (Unit => String) => String = x => "f2"
    witness def g2: (Unit => Object) => String = x => "g2"
    def h2(using x: (Unit => String) => String) = x(_ => "")
    assert(h2 == "f2", h2)
    # covariant subapplication nested in nested contra
    witness def fs2: List[(Unit => String) => String] = List(f2)
    witness def gs2: List[(Unit => Object) => String] = List(g2)
    def hs2(using xs: List[(Unit => String) => String]) = xs.head(_ => "")
    assert(hs2 == "f2", hs2)
