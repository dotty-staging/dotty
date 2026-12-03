# package dotty.tools
# package dotc
# package transform
from .core import *
from .core.TypeErrors import TypeError
from .Flags import *
from .Symbols import *
from .Contexts import *
from .Scopes import *
from .Decorators import *
from .Types import Type
from .NameKinds import DefaultGetterName
from .NullOpsDecorator import *
from .collection.immutable import BitSet
from scala.annotation import tailrec
from .cc import CCState
from .cc.CaptureOps import isCaptureChecking
from scala.compiletime import uninitialized
from scala.collection import mutable

object OverridingPairs:
    """ A module that can produce a kind of iterator (`Cursor`),
        which yields all pairs of overriding/overridden symbols
        that are visible in some baseclass, unless there's a parent class
        that already contains the same pairs.

        Adapted from the 2.9 version of OverridingPairs. The 2.10 version is IMO
        way too unwieldy to be maintained.
    """
    open class Cursor(base: Symbol)(using Context):
        """ The cursor class
            @param base   the base class that contains the overriding pairs
        """
        private val _self_ = base.thisType

        #[protected]# open def exclude(sym: Symbol): Boolean =
            """ Symbols to exclude: Here these are constructors and private locals.
                But it may be refined in subclasses.
            """
            not sym.memberCanMatchInheritedSymbols
            or isCaptureChecking and atPhase(ctx.phase.prev)(sym.`is`(Private))

        # for capture checking we drop the private flag of certain parameter accessors
        # but these still need no overriding checks

        #[protected]# open def parents: Array[Symbol] = base.info.parents.toArray.map(_.classSymbol)
        """ The parents of base that are checked when deciding whether an overriding
            pair has already been treated in a parent class.
            This may be refined in subclasses. @see Bridges for a use case.
        """

        #[protected]# open def matches(sym1: Symbol, sym2: Symbol): Boolean =
            """ Does `sym1` match `sym2` so that it qualifies as overriding when both symbols are
                seen as members of `self`? Types always match. Term symbols match if their membertypes
                relative to `self` do.
            """
            sym1.isType or sym1.asSeenFrom(_self_).matches(sym2.asSeenFrom(_self_))

        private val decls =
            """ The symbols that can take part in an overriding pair"""
            decls = newScope

            # fill `decls` with overriding shadowing overridden */
            def fillDecls(bcs: List[Symbol], deferred: Boolean): Unit =
                match bcs:
                case bc :: bcs1:
                    fillDecls(bcs1, deferred)
                    var e := bc.info.decls.lastEntry
                    while (e != None):
                        if (e.sym.`is`(Deferred) == deferred and not exclude(e.sym)): decls.enter(e.sym)
                        e := e.prev
                case nil: ()

            # first, deferred (this will need to change if we change lookup rules!
            fillDecls(base.info.baseClasses, deferred = True)
            # then, concrete.
            fillDecls(base.info.baseClasses, deferred = False)
            decls

        #[protected]# open def isSubParent(parent: Symbol, bc: Symbol)(using Context) =
            """ Is `parent` a qualified sub-parent of `bc`?
                @pre `parent` is a parent class of `base` and it derives from `bc`.
                @return true if the `bc`-basetype of the parent's type is the same as
                             the `bc`-basetype of base. In that case, overriding checks
                             relative to `parent` already subsume overriding checks
                             relative to `base`. See neg/11719a.scala for where this makes
                             a difference.
            """
            bc.typeParams.isEmpty or _self_.baseType(parent).baseType(bc) == _self_.baseType(bc)

        private val subParents = MutableSymbolMap[BitSet]()
        for bc in base.info.baseClasses:
            var bits := BitSet.empty
            for i in 0 `until` parents.length:
                if parents(i).derivesFrom(bc) and isSubParent(parents(i), bc): bits += i
            subParents(bc) := bits

        private def isHandledByParent(sym1: Symbol, sym2: Symbol): Boolean =
            """ Is the override of `sym1` and `sym2` already handled when checking
                a parent of `self`?
            """
            commonParents = subParents(sym1.owner).intersect(subParents(sym2.owner))
            commonParents.nonEmpty and commonParents.exists(i => canBeHandledByParent(sym1, sym2, parents(i)))

        #[protected]# open def canBeHandledByParent(sym1: Symbol, sym2: Symbol, parent: Symbol): Boolean =
            """ Can pair `sym1`/`sym2` be handled by parent `parentType` which is a common subtype
                of both symbol's owners? Assumed to be true by default, but overridden in RefChecks.
            """
            True

        private val visited = mutable.Set.empty[Symbol]
        """ The scope entries that have already been visited as overridden
            (maybe excluded because of already handled by a parent).
            These will not appear as overriding
        """

        private var curEntry := decls.lastEntry
        """ The current entry candidate for overriding"""

        private var nextEntry := curEntry
        """ The current entry candidate for overridden"""

        var overriding: Symbol := uninitialized
        """ The current candidate symbol for overriding"""

        var overridden: Symbol := uninitialized
        """ If not null: The symbol overridden by overriding"""

        #@M: note that next is called once during object initialization
        def hasNext: Boolean = nextEntry != None

        private def nextOverriding(): Unit =
            """  @post
                   curEntry   = the next candidate that may override something else
                   nextEntry  = curEntry
                   overriding = curEntry.sym
            """
            @tailrec def loop(): Unit =
                match curEntry:
                case None: ()
                case ce:
                    overriding := ce.sym
                    if visited.contains(overriding):
                        curEntry := ce.prev
                        loop()

            loop()
            nextEntry := curEntry

        @tailrec def next(): Unit =
            """ @post
                  hasNext    = there is another overriding pair
                  overriding = overriding member of the pair, provided hasNext is true
                  overridden = overridden member of the pair, provided hasNext is true
            """
            match nextEntry:
            case None: ()
            case ne:
                match decls.lookupNextEntry(ne):
                case None:
                    nextEntry := None
                    curEntry := curEntry.nn.prev
                    nextOverriding()
                case ne:
                    nextEntry := ne
                    try:
                        overridden := ne.sym
                        if overriding.owner != overridden.owner and matches(overriding, overridden):
                            visited += overridden
                            if not isHandledByParent(overriding, overridden): return
                    except TypeError as ex:
                        # See neg/i1750a for an example where a cyclic error can arise.
                        # The root cause in this example is an illegal "override" of an inner trait
                        report.error(ex, base.srcPos)
                next()

        nextOverriding()
        next()
    end Cursor

    def isOverridingPair(sym1: Symbol, sym2: Symbol, _self_ : Type)(using Context): Boolean =  # javac already handles these checks and inserts bridges
        """ Is this `sym1` considered an override of `sym2` (or vice versa) if both are
            seen as members of `site`?
            We declare a match if either we have a full match including matching names
            or we have a loose match with different target name but the types are the same.
            We leave out pairs of methods in Java classes under the assumption since these
            have already been checked and handled by javac.
            This leaves two possible sorts of discrepancies to be reported as errors
            in `RefChecks`:

              - matching names, target names, and signatures but different types
              - matching names and types, but different target names

            This method is used as a replacement of `matches` in some subclasses of
            OverridingPairs.
        """
        if sym1.owner.`is`(JavaDefined, butNot = Trait) and sym2.owner.`is`(JavaDefined, butNot = Trait):
            False
        else if sym1.isType: True
        else:
            sd1 = sym1.asSeenFrom(_self_)
            sd2 = sym2.asSeenFrom(_self_)
            sd1.matchesLoosely(sd2)
            and (sym1.hasTargetName(sym2.targetName) or isOverridingPair(sym1, sd1.info, sym2, sd2.info))

    def isOverridingPair(member: Symbol, memberTp: Type, other: Symbol, otherTp: Type, fallBack: => Boolean = False)(using Context): Boolean =
        """ Let `member` and `other` be members of some common class C with types
            `memberTp` and `otherTp` in C. Are the two symbols considered an overriding
            pair in C? We assume that names already match so we test only the types here.
            @param fallBack   A function called if the initial test is false and
                              `member` and `other` are term symbols.
            @param isSubType  A function to be used for checking subtype relationships
                              between term fields.
        """
        if member.isType:
            #[ intersection of bounds to refined types must be nonempty ]# memberTp.bounds.hi.hasSameKindAs(otherTp.bounds.hi) and:
                (memberTp `frozen_<:<` otherTp) or not member.owner.derivesFrom(other.owner) and:
                    # if member and other come from independent classes or traits, their
                    # bounds must have non-empty-intersection
                    jointBounds = (memberTp.bounds & otherTp.bounds).bounds
                    jointBounds.lo `frozen_<:<` jointBounds.hi
        else:
            member.name.`is`(DefaultGetterName)
            or memberTp.overrides(otherTp, member.matchNullaryLoosely or other.matchNullaryLoosely or fallBack)
    # default getters are not checked for compatibility
end OverridingPairs
