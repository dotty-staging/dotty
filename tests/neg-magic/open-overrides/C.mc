open class C(val p: Int, open val q: Int):
    open def f(x: Int) = x + 1
    def g(): Unit = ()
    val v = 1
    open val w = 2
    lazy val lv = 3
    open lazy val lw = 4
