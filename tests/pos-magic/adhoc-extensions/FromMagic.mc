from magic.language import adhocExtensions

class FromMagic(override val p: Int) extends Plain(p), T:
    override def g() = 2
    override val v = 3
    override lazy val lv = 4
    override def t = 2
