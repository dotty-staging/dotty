sealed trait HList
case class HCons[+HD, +TL](hd: HD, tl: TL) extends HList
case object HNil extends HList
sealed trait Num
case object Zero extends Num
case class Succ[N <: Num](pred: N) extends Num

object Test:
    type HNil = {HNil}
    type Zero = {Zero}

    trait Concat[Xs <: HList, Ys <: HList, Zs <: HList]:
        def concat(xs: Xs, ys: Ys): Zs

    witness def concatNil[Xs <: HList]: Concat[HNil, Xs, Xs] =
        new Concat[HNil, Xs, Xs]:
            def concat(fst: HNil, snd: Xs) = snd

    witness def concatCons[X, Xs <: HList, Ys <: HList, Zs <: HList](using ev: Concat[Xs, Ys, Zs]): Concat[HCons[X, Xs], Ys, HCons[X, Zs]] =
        new Concat[HCons[X, Xs], Ys, HCons[X, Zs]]:
            def concat(xs: HCons[X, Xs], ys: Ys): HCons[X, Zs] = HCons(xs.hd, ev.concat(xs.tl, ys))

    def concat[Xs <: HList, Ys <: HList, Zs <: HList](xs: Xs, ys: Ys)(using ev: Concat[Xs, Ys, Zs]): Zs =
        ev.concat(xs, ys)

    val xs = HCons(1, HCons("A", HNil))
    val ys = HCons(True, HNil)
    val zs = concat(xs, ys)
    val zs1: HCons[Int, HCons[String, HCons[Boolean, HNil]]] = zs

    trait At[Xs <: HList, N <: Num]:
        type Out
        def at(xs: Xs, n: N): Out

    witness def atZero[XZ, Xs <: HList]: {_: At[HCons[XZ, Xs], Zero] with type Out = XZ} =
        new At[HCons[XZ, Xs], Zero]:
            type Out = XZ
            def at(xs: HCons[XZ, Xs], n: Zero) = xs.hd

    witness def atSucc[XX, Xs <: HList, N <: Num](using ev: At[Xs, N]): {_: At[HCons[XX, Xs], Succ[N]] with type Out = ev.Out} =
        new At[HCons[XX, Xs], Succ[N]]:
            type Out = ev.Out
            def at(xs: HCons[XX, Xs], n: Succ[N]): Out = ev.at(xs.tl, n.pred)

    def at[Xs <: HList, N <: Num](xs: Xs, n: N)(using ev: At[Xs, N]): ev.Out = ev.at(xs, n)

    def main(args: Array[String]) =
        ys1 = HCons(1, HNil)
        println(at(ys1, Zero))
        ys2 = HCons(1, HCons("A", HNil))
        y2 = at(ys2, Succ(Zero))
        println(at(ys2, Succ(Zero)))
        ys3 = HCons(1, HCons("A", HCons(True, HNil)))
        println(at(ys3, Succ(Succ(Zero))))
        ys4 = HCons(1, HCons("A", HCons(True, HCons(1.0, HNil))))
        println(at(ys4, Succ(Succ(Zero))))
        println(zs1)
        println(at(zs1, Zero))
        println(at(zs1, Succ(Zero)))
        println(at(zs1, Succ(Succ(Zero))))
