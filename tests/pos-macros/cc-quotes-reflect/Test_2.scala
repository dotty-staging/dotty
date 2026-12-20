import language.experimental.captureChecking

class MyCap extends caps.SharedCapability

def useMacro(c: MyCap, x: Object^{c}): String =
  CapMacro.inspectTree {
    val y: Object^{c} = x
    val z: Object^ = x
    val f: () ->{c} Int = () => 1
    def byName(g: ->{c} Int): Int = g
    (y, z, f, byName(1))
  }
