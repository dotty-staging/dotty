# package dotty.tools.dotc
# package core
from .Types import *
import scala.util.hashing.MurmurHash3 as hashing
from .annotation import tailrec

object Hashable:
    open class SomeBinders(open val tp: BindingType, open val next: Binders)
    """ A null terminated list of BindingTypes. We use `null` here for efficiency"""

    type Binders = SomeBinders | Null

    open class SomeBinderPairs(tp1: BindingType, tp2: BindingType, next: BinderPairs):
        """ A null terminated list of pairs of BindingTypes. Used for isomorphism tests."""
        @tailrec def matches(t1: Type, t2: Type): Boolean =
            (t1 `eq` tp1) and (t2 `eq` tp2) or next != None and next.matches(t1, t2)

    type BinderPairs = SomeBinderPairs | Null

    inline val NotCached = 0
    """ A hash value indicating that the underlying type is not
        cached in uniques.
    """

    private[core] inline val NotCachedAlt = Int.MinValue
    """ An alternative value returned from `hash` if the
        computed hashCode would be `NotCached`.
    """

    private[core] inline val HashUnknown = 1234
    """ A value that indicates that the hash code is unknown"""

    private[core] inline val HashUnknownAlt = 4321
    """ An alternative value if computeHash would otherwise yield HashUnknown"""

trait Hashable:
    from .Hashable import *
    #[protected]# open def hashSeed: Int = getClass.hashCode

    #[protected]# def finishHash(hashCode: Int, arity: Int): Int =
        avoidSpecialHashes(hashing.finalizeHash(hashCode, arity))

    def typeHash(bs: Binders, tp: Type): Int =
        if (bs == None or tp.hashIsStable): tp.hash else: tp.computeHash(bs)

    open def identityHash(bs: Binders): Int = avoidSpecialHashes(System.identityHashCode(self))

    #[protected]# open def finishHash(bs: Binders, seed: Int, arity: Int, tp: Type): Int =
        elemHash = typeHash(bs, tp)
        if (elemHash == NotCached): return NotCached
        finishHash(hashing.mix(seed, elemHash), arity + 1)

    #[protected]# open def finishHash(bs: Binders, seed: Int, arity: Int, tp1: Type, tp2: Type): Int =
        elemHash = typeHash(bs, tp1)
        if (elemHash == NotCached): return NotCached
        finishHash(bs, hashing.mix(seed, elemHash), arity + 1, tp2)

    #[protected]# open def finishHash(bs: Binders, seed: Int, arity: Int, tps: List[Type]): Int =
        var h := seed
        var xs := tps
        var len := arity
        while (not xs.isEmpty):
            elemHash = typeHash(bs, xs.head)
            if (elemHash == NotCached): return NotCached
            h := hashing.mix(h, elemHash)
            xs := xs.tail
            len += 1
        finishHash(h, len)

    #[protected]# open def finishHash(bs: Binders, seed: Int, arity: Int, tp: Type, tps: List[Type]): Int =
        elemHash = typeHash(bs, tp)
        if (elemHash == NotCached): return NotCached
        finishHash(bs, hashing.mix(seed, elemHash), arity + 1, tps)

    #[protected]# def doHash(x: AnyRef): Int = finishHash(hashing.mix(hashSeed, x.hashCode), 1)
    #[protected]# def doHash(bs: Binders, tp: Type): Int = finishHash(bs, hashSeed, 0, tp)

    #[protected]# def doHash(bs: Binders, x1: AnyRef, tp2: Type): Int =
        finishHash(bs, hashing.mix(hashSeed, x1.hashCode), 1, tp2)

    #[protected]# def doHash(bs: Binders, x1: Int, tp2: Type): Int =
        finishHash(bs, hashing.mix(hashSeed, x1), 1, tp2)

    #[protected]# def doHash(bs: Binders, x1: Int, tp2: Type, tp3: Type): Int =
        finishHash(bs, hashing.mix(hashSeed, x1), 1, tp2, tp3)

    #[protected]# def doHash(bs: Binders, tp1: Type, tp2: Type): Int =
        finishHash(bs, hashSeed, 0, tp1, tp2)

    #[protected]# def doHash(bs: Binders, x1: AnyRef, tp2: Type, tp3: Type): Int =
        finishHash(bs, hashing.mix(hashSeed, x1.hashCode), 1, tp2, tp3)

    #[protected]# def doHash(bs: Binders, tp1: Type, tps2: List[Type]): Int =
        finishHash(bs, hashSeed, 0, tp1, tps2)

    #[protected]# def doHash(bs: Binders, x1: AnyRef, tp2: Type, tps3: List[Type]): Int =
        finishHash(bs, hashing.mix(hashSeed, x1.hashCode), 1, tp2, tps3)

    #[protected]# def doHash(x1: Int, x2: Int): Int =
        finishHash(hashing.mix(hashing.mix(hashSeed, x1), x2), 1)

    #[protected]# def addDelta(elemHash: Int, delta: Int): Int =
        if (elemHash == NotCached): NotCached else: avoidSpecialHashes(elemHash + delta)

    #[protected]# open def avoidSpecialHashes(h: Int): Int =
        if (h == NotCached): NotCachedAlt
        else if (h == HashUnknown): HashUnknownAlt
        else: h
