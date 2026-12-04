# package dotty.tools.dotc
# package core
from .TypeErrors import TypeError
from .Types import *
from .Contexts import *
from .util.Stats import *
from .Hashable import *
from .Names import *
from .config import Config
from .Symbols import Symbol
from .Decorators import *
from .util import WeakHashSet, Stats
from .WeakHashSet import Entry
from scala.annotation import tailrec

open class Uniques extends WeakHashSet[Type](Config.initialUniquesCapacity):
    override open def hash(x: Type): Int = x.hash
    override open def isEqual(x: Type, y: Type) = x.equals(y)

object Uniques:
    """ Defines operation `unique` for hash-consing types.
        Also defines specialized hash sets for hash consing uniques of a specific type.
        All sets offer a `enterIfNew` method which checks whether a type
        with the given parts exists already and creates a new one if not.
    """
    private inline def recordCaching(tp: Type): Unit = recordCaching(tp.hash, tp.getClass)

    private inline def recordCaching(h: Int, clazz: Class[?]): Unit =
        if monitored:
            if h == NotCached:
                record("uncached-types")
                record(s"uncached: {clazz}")
            else:
                record("cached-types")
                record(s"cached: {clazz}")

    def unique[T <: Type](tp: T)(using Context): T =
        recordCaching(tp)
        if tp.hash == NotCached: tp else: ctx.uniques.put(tp).asInstanceOf[T]

    class NamedTypeUniques extends WeakHashSet[NamedType](Config.initialUniquesCapacity * 4), Hashable:
        override def hash(x: NamedType): Int = x.hash

        def enterIfNew(prefix: Type, designator: Designator, isTerm: Boolean)(using Context): NamedType =
            h = doHash(None, designator, prefix)
            if monitored: recordCaching(h, classOf[NamedType])

            def newType =
                try:
                    if isTerm: new CachedTermRef(prefix, designator, h) else: new CachedTypeRef(prefix, designator, h)
                except InvalidPrefix as ex: badPrefix(prefix, designator)

            if h == NotCached: newType
            else:
                # Inlined from WeakHashSet#put
                Stats.record(statsItem("put"))
                removeStaleEntries()
                bucket = index(h)
                oldHead = table(bucket)

                @tailrec def linkedListLoop(entry: Entry[NamedType] | Null): NamedType =
                    match entry:
                    case None: addEntryAt(bucket, newType, h, oldHead)
                    case _:
                        if entry.hash == h:
                            e = entry.get
                            if e != None and (e.prefix `eq` prefix) and (e.designator `eq` designator) and (e.isTerm == isTerm):
                                e
                            else: linkedListLoop(entry.tail)
                        else: linkedListLoop(entry.tail)

                linkedListLoop(oldHead)
        end enterIfNew

        private def badPrefix(prefix: Type, desig: Designator)(using Context): Nothing =
            def name =
                match desig:
                case (desig: Name): desig
                case (desig: Symbol): desig.name

            raise TypeError(em"invalid prefix {prefix} when trying to form {prefix} . {name}")
    end NamedTypeUniques

    class AppliedUniques extends WeakHashSet[AppliedType](Config.initialUniquesCapacity * 2), Hashable:
        override def hash(x: AppliedType): Int = x.hash

        def enterIfNew(tycon: Type, args: List[Type]): AppliedType =
            h = doHash(None, tycon, args)
            def newType = new CachedAppliedType(tycon, args, h)
            if monitored: recordCaching(h, classOf[CachedAppliedType])
            if h == NotCached: newType
            else:
                # Inlined from WeakHashSet#put
                Stats.record(statsItem("put"))
                removeStaleEntries()
                bucket = index(h)
                oldHead = table(bucket)

                @tailrec def linkedListLoop(entry: Entry[AppliedType] | Null): AppliedType =
                    match entry:
                    case None: addEntryAt(bucket, newType, h, oldHead)
                    case _:
                        if entry.hash == h:
                            e = entry.get
                            if e != None and (e.tycon `eq` tycon) and e.args.eqElements(args): e
                            else: linkedListLoop(entry.tail)
                        else: linkedListLoop(entry.tail)

                linkedListLoop(oldHead)
    end AppliedUniques
end Uniques
