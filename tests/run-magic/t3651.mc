class Klass[@specialized(Long) A](val a: A)
class LongKlass(override val a: Long) extends Klass[Long](a)

object Test:
    def main(args: Array[String]): Unit =
        lk = new LongKlass(10)
        a = lk.a
