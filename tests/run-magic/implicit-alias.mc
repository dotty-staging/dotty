object Test extends App:
    class TC:
        println("TC")

    class TC1
    witness object given_TC1 extends TC1()
    class TV(val tc: TC) extends AnyVal

    trait C:
        val x: TC
        witness val given_TC: TC = x
        summon[TC]
        summon[TC]

    class D extends C:
        override val x = new TC

    locally:
        println("= new")
        witness val t: TC = new TC
        summon[TC]
        summon[TC]
    locally:
        println("= x")
        new D
    locally:
        println("= new VC")
        witness val t: TV = new TV(new TC)
        summon[TV]
        summon[TV]

    class TCC:
        val tc: TC = new TC

    val tcc = new TCC
    locally:
        println("= x.y")
        witness val t: TC = tcc.tc
        summon[TC]
        summon[TC]
    locally:
        println("with given")
        witness def t(using TC1): TC = new TC
        summon[TC]
        summon[TC]
    locally:
        println("with type params")
        witness def t[X]: TC = new TC
        summon[TC]
        summon[TC]
