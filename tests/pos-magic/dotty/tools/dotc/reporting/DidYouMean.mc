# package dotty.tools
# package dotc
# package reporting
from core import *
from Contexts import *
from Decorators import *
from Symbols import *
from Names import *
from Types import *
from Flags import *
from typer.ProtoTypes import SelectionProto
from collection import mutable

object DidYouMean:
    """ A utility object to support "did you mean" hinting"""
    def kindOK(sym: Symbol, isType: Boolean, isApplied: Boolean)(using Context): Boolean =
        if isType: sym.isType else: sym.isTerm or isApplied and sym.isClass and not sym.`is`(ModuleClass)

    # also count classes if followed by `(` since they have constructor proxies,
    # but these don't show up separately as members
    # Note: One need to be careful here not to complete symbols. For instance,
    # we run into trouble if we ask whether a symbol is a legal value.

    def memberCandidates(site: Type, isType: Boolean, isApplied: Boolean)(using Context): collection.Set[Symbol] =
        """ The names of all non-synthetic, non-private members of `site`
            that are of the same type/term kind as the missing member.
        """
        [sym
        for bc in site.widen.baseClasses.toSet
        for sym in bc.info.decls.filter: sym =>
            kindOK(sym, isType, isApplied) and not sym.isConstructor
            and not sym.flagsUNSAFE.isOneOf(Synthetic | Private)
        ]

    case class Binding(name: Name, sym: Symbol, site: Type)

    def inScopeCandidates(isType: Boolean, isApplied: Boolean, rootImportOK: Boolean)(using Context): collection.Set[Binding] =
        """ The name, symbol, and prefix type of all non-synthetic declarations that are
            defined or imported in some enclosing scope and that are of the same type/term
            kind as the missing member.
        """
        val acc = collection.mutable.Set[Binding]()

        def nextInteresting(ctx: Context): Context =
            if ctx.outer.isImportContext or ctx.outer.scope != ctx.scope or ctx.outer.owner.isClass and ctx.outer.owner != ctx.owner or (ctx.outer `eq` NoContext):
                ctx.outer
            else: nextInteresting(ctx.outer)

        val ignoredRootImports = mutable.Set.empty[Symbol]

        def recur()(using Context): Unit =
            val imp = ctx.importInfoIfImportContext
            if imp `ne` None:
                if imp.isRootImport and not rootImportOK: ()  # done
                else:
                    match imp.importSym.info:
                    case ImportType(expr) if not ignoredRootImports.contains(expr.symbol):
                        val candidates = memberCandidates(expr.tpe, isType, isApplied)
                        if imp.isWildcardImport:
                            for cand in candidates:
                                if not imp.excluded.contains(cand.name.toTermName): acc += Binding(cand.name, cand, expr.tpe)
                        for sel in imp.selectors:
                            val selStr = sel.name.show
                            if sel.name == sel.rename:
                                for cand in candidates:
                                    if cand.name.toTermName.show == selStr: acc += Binding(cand.name, cand, expr.tpe)
                            else if not sel.isUnimport:
                                for cand in candidates:
                                    if cand.name.toTermName.show == selStr:
                                        acc += Binding(sel.rename.likeSpaced(cand.name), cand, expr.tpe)
                        if imp.unimported.exists: ignoredRootImports += imp.unimported
                    case _: ()
                recur()(using nextInteresting(ctx))
            else if ctx `ne` NoContext:
                if ctx.owner.isClass:
                    for sym in memberCandidates(ctx.owner.typeRef, isType, isApplied):
                        acc += Binding(sym.name, sym, ctx.owner.thisType)
                else:
                    ctx.scope.foreach: sym =>
                        if kindOK(sym, isType, isApplied) and not sym.isConstructor and not sym.flagsUNSAFE.`is`(Synthetic):
                            acc += Binding(sym.name, sym, NoPrefix)
                recur()(using nextInteresting(ctx))
        end recur

        recur()
        acc
    end inScopeCandidates

    def distance(s1: String, s2: String): Int =
        """ The Levenshtein distance between two strings"""
        val dist = Array.ofDim[Int](s2.length + 1, s1.length + 1)
        for j in 0 `to` s2.length:
            for i in 0 `to` s1.length:
                dist(j)(i) :=
                    if j == 0: i
                    else if i == 0: j
                    else if s2(j - 1) == s1(i - 1): dist(j - 1)(i - 1)
                    else: (dist(j - 1)(i) `min` dist(j)(i - 1) `min` dist(j - 1)(i - 1)) + 1
        dist(s2.length)(s1.length)

    extension [S <: Symbol | Binding](candidates: collection.Set[S]):
        def closestTo(str: String, maxDist: Int = 3)(using Context): List[(Int, S)] =
            """ List of possible candidate names with their Levenshtein distances
                to the name `from` of the missing member.
                @param maxDist  Maximal number of differences to be considered for a hint
                                A distance qualifies if it is at most `maxDist`, shorter than
                                the lengths of both the candidate name and the missing member name
                                and not greater than half the average of those lengths.
            """
            def nameStr(cand: S): String =
                match cand:
                case (sym: Symbol): sym.name.show
                case (bdg: Binding): bdg.name.show

            candidates.toList.map(cand => (distance(nameStr(cand), str), cand)).filter((d, cand) =>
                d <= maxDist and d * 4 <= str.length + nameStr(cand).length and d < str.length
                and d < nameStr(cand).length
            ).sortBy((d, cand) => (d, nameStr(cand)))
            # sort by distance first, alphabetically second

    def didYouMean(candidates: List[(Int, Binding)], proto: Type, prefix: String)(using Context): String =
        def qualifies(b: Binding)(using Context): Boolean =
            try:
                val valueOK =
                    match proto:
                    case (_: SelectionProto): True
                    case _: not b.sym.isNoValue

                val accessOK = b.sym.isAccessibleFrom(b.site)
                valueOK and accessOK
            except Exception as ex: False

        # exceptions might arise when completing (e.g. malformed class file, or cyclic reference)

        def showName(name: Name, sym: Symbol)(using Context): String =
            if sym.`is`(ModuleClass): s"{name.show}.type" else: name.show

        def alternatives(distance: Int, candidates: List[(Int, Binding)]): List[Binding] =
            match candidates:
            case (d, b) :: rest if d == distance:
                if qualifies(b): b :: alternatives(distance, rest) else: alternatives(distance, rest)
            case _: Nil

        def recur(candidates: List[(Int, Binding)]): String =
            match candidates:
            case (d, b) :: rest if d != 0 or b.sym.`is`(ModuleClass):
                #[ Avoid repeating the same name in "did you mean" ]# if qualifies(b):
                    def hint(b: Binding) = prefix + showName(b.name, b.sym)
                    val alts = alternatives(d, rest).filter(_.name != b.name).map(hint).take(3).distinct
                    val suffix = if alts.isEmpty: "" else: alts.mkString(" or perhaps ", " or ", "?")
                    s" - did you mean {hint(b)}?{suffix}"
                else: recur(rest)
            case _: ""

        recur(candidates)
    end didYouMean
end DidYouMean
