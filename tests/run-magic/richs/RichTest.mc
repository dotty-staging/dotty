trait RichTest:
    val s1 = "abc"
    val s2 = "abc\\txyz\\n"
    val s3 = "abc\n              xyz"
    val s4 = "abc\n              |xyz"
    val s5 = "abc\n              #xyz"

    def getObjectName: String =
        cn = self.getClass().getName()
        cn.substring(0, cn.length - 1)

    def length[A](it: Iterator[A]) = it.toList.length
    def length[A](it: Iterable[A]) = it.toList.length
    def run: Unit
