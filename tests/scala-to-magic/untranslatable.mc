trait Base[{{F[_]}}, +A]:
    def f: Int
    type T[#[+]#X] = List[X]
    {{def this(x: Int) = this()}}

object Main:
    def tryIt(): Int =
        try: 1 / 0
        except {{case NonFatal(e)}}: 2

    witness val _anonymous_ : Ordering[Base[List, Int]] = Ordering.by(_.f)

    trait U:
        #[abstract]# override def toString = ""

    #[abstract]# case class AC(x: Int)
    #[implicit]# val i: Int = 3
    val a = 1
    val b = 1
    def g(f: Int => Int, xs: *Int) = f(1)
    def h = g({{{ case x => x }}}, 1, 2)
    var w: Int := {{_}}

    def local =
        lazy val z = 1
        z

    def open(open: Int) = open

    def leftBlock(b: Boolean) =
        {{b || {
        val y = 1
        y > 0
        }}} or b

    def assignBlock(): Unit =
        {{w += {
        val y = 1
        y
        }}}
