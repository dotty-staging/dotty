#[ NSC -- new Scala compiler
 * Copyright 2005-2012 LAMP/EPFL
 * @author  Martin Odersky
]#

# package dotty.tools
# package dotc
# package core
from Symbols import *
from Types import TermRef, NoPrefix
from Flags import *
from Names import *
from Contexts import *
from Phases import *
from Denotations import *
from printing.Texts import *
from printing import Printer
from SymDenotations import NoDenotation
from collection import mutable

object Scopes:
    private inline val FillFactor = 2.0 / 3.0
    """ Maximal fill factor of hash table"""

    private inline val MinHashedScopeSize = 8
    """ A hashtable is created once current size exceeds MinHash * FillFactor
        The initial hash table has twice that size (i.e 16).
        This value must be a power of two, so that the index of an element can
        be computed as element.hashCode & (hashTable.length - 1)
    """

    private inline val MaxRecursions = 1000
    """ The maximal permissible number of recursions when creating
        a hashtable
    """

    private type SymbolSynthesizer = Name => Context ?=> Symbol
    """ A function that optionally produces synthesized symbols with
        the given name in the given context. Returns `NoSymbol` if the
        no symbol should be synthesized for the given name.
    """

    class ScopeEntry private[Scopes] (val name: Name, _sym: Symbol, val owner: Scope):
        var sym: Symbol := _sym

        var tail: ScopeEntry | Null := None
        """ the next entry in the hash bucket"""

        var prev: ScopeEntry | Null := None
        """ the preceding entry in this scope"""

        override def toString: String = sym.toString

    trait Scope extends printing.Showable:
        """ A scope contains a set of symbols. It can be an extension
            of some outer scope, from which it inherits all symbols.
            This class does not have any methods to add symbols to a scope
            or to delete them. These methods are provided by subclass
            MutableScope.
        """
        private[dotc] def lastEntry: ScopeEntry | Null
        """ The last scope-entry from which all others are reachable via `prev`"""

        def size: Int
        """ The number of symbols in this scope (including inherited ones
            from outer scopes).
        """

        def nestingLevel: Int
        """ The number of scopes enclosing this scope."""

        def toList(using Context): List[Symbol]
        """ The symbols in this scope in the order they were entered;
            inherited from outer ones first.
        """

        def iterator(using Context): Iterator[Symbol] = toList.iterator
        """ Return all symbols as an iterator in the order they were entered in this scope."""

        def isEmpty: Boolean = lastEntry == None
        """ Is the scope empty?"""

        def foreach[U](f: Symbol => U)(using Context): Unit = toList.foreach(f)
        """ Applies a function f to all Symbols of this Scope."""

        def filter(p: Symbol => Boolean)(using Context): List[Symbol] = toList.filter(p)
        """ Selects all Symbols of this Scope which satisfy a predicate."""

        def exists(p: Symbol => Boolean)(using Context): Boolean = toList.exists(p)
        """ Tests whether a predicate holds for at least one Symbol of this Scope."""

        def find(p: Symbol => Boolean)(using Context): Symbol = toList.find(p).getOrElse(NoSymbol)
        """ Finds the first Symbol of this Scope satisfying a predicate, if any."""

        def cloneScope(using Context): MutableScope
        """ Returns a new mutable scope with the same content as this one."""

        def lookupEntry(name: Name)(using Context): ScopeEntry | Null
        """ Lookup a symbol entry matching given name."""

        def lookupNextEntry(entry: ScopeEntry)(using Context): ScopeEntry | Null
        """ Lookup next entry with same name as this one"""

        def lookup(name: Name)(using Context): Symbol =
            """ Lookup a symbol"""
            val e = lookupEntry(name)
            if (e == None): NoSymbol else: e.sym

        def lookupAll(name: Name)(using Context): Iterator[Symbol] =
            """ Returns an iterator yielding every symbol with given name in this scope."""
            new Iterator[Symbol]:
                var e := lookupEntry(name)
                def hasNext: Boolean = e != None

                def next(): Symbol =
                    match e:
                    case None: raise new NoSuchElementException
                    case ee:
                        e := lookupNextEntry(ee)
                        ee.sym

        def contains(name: Name, sym: Symbol)(using Context): Boolean =
            """ Does this scope contain a reference to `sym` when looking up `name`?"""
            var e := lookupEntry(name)
            while e != None and e.sym != sym: e := lookupNextEntry(e)
            e != None

        def denotsNamed(name: Name)(using Context): PreDenotation =
            """ The denotation set of all the symbols with given name in this scope
                Symbols occur in the result in reverse order relative to their occurrence
                in `this.toList`.
            """
            var syms: PreDenotation := NoDenotation
            var e := lookupEntry(name)
            while (e != None):
                syms := syms `union` e.sym.denot
                e := lookupNextEntry(e)
            syms

        def filteredScope(keep: Symbol => Boolean, rename: Symbol => Name | Null = _ => None)(using Context): Scope =
            """ The scope that keeps only those symbols from this scope that match the
                given predicates, renamed with the given rename function.
                If renaming is not needed for a symbol, the rename function should return `null`.
                If all symbols match and none are renamed, returns the scope itself, otherwise
                a copy with the matching and renamed symbols.
            """
            var result: MutableScope | Null := None
            for sym in iterator:
                def drop() =
                    if result == None: result := cloneScope
                    result.nn.unlink(sym)

                if keep(sym):
                    val newName = rename(sym)
                    if newName != None:
                        drop()
                        result.nn.enter(newName, sym)
                else: drop()
            # TODO: `if result == null then this else result` should work here, improve flow typing to handle it
            match result:
            case None: self
            case r: r

        def implicitDecls(using Context): List[TermRef] = Nil
        def openForMutations: MutableScope = unsupported("openForMutations")
        def toText(printer: Printer): Text = printer.toText(self)
        def checkConsistent()(using Context): Unit = ()

        #[protected]# def ensureComplete()(using Context): Unit = ()
        """ Ensure that all elements of this scope have been entered.
            Overridden by SymbolLoaders.PackageLoader#PackageScope, where it
            makes sure that all names with `$`'s have been added.
        """

    class MutableScope #[protected[Scopes]]# (initElems: ScopeEntry | Null, initSize: Int, val nestingLevel: Int) extends Scope:
        """ A subclass of Scope that defines methods for entering and
            unlinking entries.
            Note: constructor is protected to force everyone to use the factory methods instead.
        """
        {{<protected[Scopes] def this(base: Scope)(using Context) =
          this(base.lastEntry, base.size, base.nestingLevel + 1)
          ensureCapacity(MinHashedScopeSize)>}}
        """ Scope shares elements with `base`"""

        {{<def this(nestingLevel: Int) = this(null, 0, nestingLevel)>}}
        private[dotc] var lastEntry: ScopeEntry | Null := initElems

        private var _size := initSize
        """ The size of the scope"""

        override def size: Int = _size

        private var hashTable: Array[ScopeEntry | Null] | Null := None
        """ the hash table"""

        private var elemsCache: List[Symbol] | Null := None
        """ a cache for all elements, to be used by symbol iterator."""

        private var synthesize: SymbolSynthesizer | Null := None
        """ The synthesizer to be used, or `null` if no synthesis is done on this scope"""

        def useSynthesizer(s: SymbolSynthesizer): Unit = synthesize := s
        """ Use specified synthesize for this scope"""

        #[protected]# def newScopeLikeThis(): MutableScope = new MutableScope(nestingLevel)

        def cloneScope(using Context): MutableScope =
            """ Clone scope, taking care not to force the denotations of any symbols in the scope."""
            val entries = new mutable.ArrayBuffer[ScopeEntry]
            var e := lastEntry
            while ((e != None) and e.owner == self):
                entries += e
                e := e.prev
            val scope = newScopeLikeThis()
            for i in entries.length - 1 `to` 0 `by` -1:
                val e = entries(i)
                scope.newScopeEntry(e.name, e.sym)
            scope.synthesize := synthesize
            scope

        #[protected]# def newScopeEntry(name: Name, sym: Symbol)(using Context): ScopeEntry =
            """ create and enter a scope entry with given name and symbol"""
            ensureCapacity:
                match hashTable:
                case None: MinHashedScopeSize
                case ht: ht.length
            val e = new ScopeEntry(name, sym, self)
            e.prev := lastEntry
            lastEntry := e
            if (hashTable != None): enterInHash(e)
            _size += 1
            elemsCache := None
            e

        private def enterInHash(e: ScopeEntry)(using Context): Unit =
            val ht = hashTable.nn  # cannot be null here
            val idx = e.name.hashCode & (ht.length - 1)
            e.tail := ht(idx)
            assert(e.tail != e)
            ht(idx) := e

        def enter[T <: Symbol](sym: T)(using Context): T =
            """ enter a symbol in this scope."""
            if (sym.isType and ctx.phaseId <= typerPhase.id):
                assert(
                    lookup(sym.name) == NoSymbol,
                    s"duplicate {sym.debugString}; previous was {lookup(sym.name).debugString}"
                )
            # !!! DEBUG
            enter(sym.name, sym)

        def enter[T <: Symbol](name: Name, sym: T)(using Context): T =
            newScopeEntry(name, sym)
            sym

        def enterUnique(sym: Symbol)(using Context): Unit =
            """ enter a symbol, asserting that no symbol with same name exists in scope"""
            assert(lookup(sym.name) == NoSymbol, (sym.showLocated, lookup(sym.name).showLocated))
            enter(sym)

        private def ensureCapacity(tableSize: Int)(using Context): Unit =
            if (size >= tableSize * FillFactor): createHash(tableSize * 2)

        private def createHash(tableSize: Int)(using Context): Unit =
            if (size > tableSize * FillFactor): createHash(tableSize * 2)
            else:
                hashTable := new Array[ScopeEntry | Null](tableSize)
                enterAllInHash(lastEntry)
                # checkConsistent() // DEBUG

        private def enterAllInHash(e: ScopeEntry | Null, n: Int = 0)(using Context): Unit =
            if (e != None):
                if (n < MaxRecursions):
                    enterAllInHash(e.prev, n + 1)
                    enterInHash(e)
                else:
                    var entries: List[ScopeEntry] := List()
                    var ee: ScopeEntry | Null := e
                    while (ee != None):
                        entries := ee :: entries
                        ee := ee.prev
                    entries `foreach` enterInHash

        def unlink(e: ScopeEntry)(using Context): Unit =
            """ Remove entry from this scope (which is required to be present)"""
            if (lastEntry == e): lastEntry := e.prev
            else:
                var e1 := lastEntry.nn
                while (e1.prev != e): e1 := e1.prev.nn
                e1.prev := e.prev
            val ht = hashTable
            if (ht != None):
                val index = e.name.hashCode & (ht.length - 1)
                var e1 := ht(index)
                if (e1 == e): ht(index) := e.tail
                else:
                    while (e1.nn.tail != e): e1 := e1.nn.tail
                    e1.nn.tail := e.tail
            elemsCache := None
            _size -= 1

        def unlink(sym: Symbol)(using Context): Unit = unlink(sym, sym.name)
        """ remove symbol from this scope if it is present"""

        def unlink(sym: Symbol, name: Name)(using Context): Unit =
            """ remove symbol from this scope if it is present under the given name"""
            var e := lookupEntry(name)
            while (e != None):
                if (e.sym == sym): unlink(e)
                e := lookupNextEntry(e)

        def replace(prev: Symbol, replacement: Symbol)(using Context): Unit =
            """ Replace symbol `prev` (if it exists in current scope) by symbol `replacement`.
                @pre `prev` and `replacement` have the same name.
            """
            require(prev.name == replacement.name)
            var e := lookupEntry(prev.name)
            while (e != None):
                if (e.sym == prev): e.sym := replacement
                e := lookupNextEntry(e)
            elemsCache := None

        override def lookupEntry(name: Name)(using Context): ScopeEntry | Null =
            """ Lookup a symbol entry matching given name."""
            var e: ScopeEntry | Null := None
            val ht = hashTable
            if (ht != None):
                e := ht(name.hashCode & (ht.length - 1))
                while ((e != None) and e.name != name): e := e.tail
            else:
                e := lastEntry
                while ((e != None) and e.name != name): e := e.prev
            if e != None: e
            else:
                match synthesize:
                case None: None
                case s:
                    val sym = s(name)
                    if (sym.exists): newScopeEntry(sym.name, sym) else: e

        override def lookupNextEntry(entry: ScopeEntry)(using Context): ScopeEntry | Null =
            """ lookup next entry with same name as this one"""
            if hashTable != None:
                var e: ScopeEntry | Null := entry.tail
                while e != None and e.name != entry.name: e := e.tail
                e
            else:
                var e: ScopeEntry | Null := entry.prev
                while e != None and e.name != entry.name: e := e.prev
                e

        override def toList(using Context): List[Symbol] =
            """ Returns all symbols as a list in the order they were entered in this scope.
                Does _not_ include the elements of inherited scopes.
            """
            if (elemsCache == None):
                ensureComplete()
                elemsCache := Nil
                var e := lastEntry
                while ((e != None) and e.owner == self):
                    elemsCache := e.sym :: elemsCache.nn
                    e := e.prev
            elemsCache.nn

        override def implicitDecls(using Context): List[TermRef] =
            ensureComplete()
            val irefs = new mutable.ListBuffer[TermRef]
            var e := lastEntry
            while (e != None):
                if (e.sym.isOneOf(GivenOrImplicitVal)):
                    val d = e.sym.denot
                    irefs += TermRef(NoPrefix, d.symbol.asTerm).withDenot(d)
                e := e.prev
            irefs.toList

        def sorted(using Context): List[Symbol] = toList
        """ Vanilla scope - symbols are stored in declaration order."""

        override def openForMutations: MutableScope = self

        override def checkConsistent()(using Context): Unit =
            """ Check that all symbols in this scope are in their correct hashtable buckets."""
            ensureComplete()
            var e := lastEntry
            while (e != None):
                var e1 := lookupEntry(e.name)
                while (e1 != e and e1 != None): e1 := lookupNextEntry(e1)
                assert(e1 == e, s"PANIC: Entry {e.nn.name} is badly linked")
                e := e.prev

    def newScope(using Context): MutableScope = new MutableScope(ctx.nestingLevel + 1)
    """ Create a new scope"""

    def newScope(nestingLevel: Int): MutableScope = new MutableScope(nestingLevel)

    def newScopeWith(elems: *Symbol)(using Context): MutableScope =
        """ Create a new scope with given initial elements"""
        val scope = newScope
        elems `foreach` scope.enter
        scope

    object EmptyScope extends Scope:
        """ The empty scope (immutable)."""
        override private[dotc] def lastEntry: ScopeEntry | Null = None
        override def size: Int = 0
        override def nestingLevel: Int = 0
        override def toList(using Context): List[Symbol] = Nil
        override def cloneScope(using Context): MutableScope = newScope(nestingLevel)
        override def lookupEntry(name: Name)(using Context): ScopeEntry | Null = None
        override def lookupNextEntry(entry: ScopeEntry)(using Context): ScopeEntry | Null = None
