# package dotty.tools
# package dotc
# package typer
from .backend.sjs import JSDefinitions
from .core import *
from .core.TypeErrors import CyclicReference
from .ast import TreeTypeMap, tpd, untpd
from .util.Spans import *
from .util.Stats import monitored, record
from .printing import Printer, Showable
from .printing.Texts import *
from .Contexts import *
from .Types import *
from .Flags import *
from .Mode import ImplicitsEnabled
from .NameKinds import ContextBoundParamName, LazyImplicitName
from .Symbols import *
from .Types import *
from .Decorators import *
from .Names import *
from .StdNames import *
from .ProtoTypes import *
from .ErrorReporting import *
from .Inferencing import fullyDefinedType, isFullyDefined, ForceDegree
from .Scopes import newScope
from .Typer import BindingPrec
from .BindingPrec import *
from .Hashable import *
from .util import EqHashMap, Stats
from .config import Config, Feature, SourceVersion
from .Feature import migrateTo3, sourceVersion
from .config.Printers import implicits, implicitsDetailed
from .collection import mutable
from .reporting import *
from .reporting.messages import GivenSearchPriorityWarning, ImplicitSearchTooLargeWarning, MissingImplicitArgument
from .Message import Note
from .transform import Splicer
from .annotation import tailrec
from .NullOpsDecorator import stripNull
from .magic.MagicTyper import withoutInapplicableConversions
from scala.annotation.internal import sharable
from scala.annotation import nowarn, threadUnsafe
from scala.compiletime import uninitialized
from .Implicits import *

class SearchRoot extends SearchHistory:
    """The state corresponding to the outermost context of an implicit searcch."""
    val root = self
    val byname = False
    def openSearchPairs = Nil

    var nestedSearches: Int := 0
    """ How many expressions were constructed so far in the current toplevel implicit search?"""

    var myImplicitDictionary: mutable.Map[Type, (TermRef, tpd.Tree)] | Null := None
    """ The dictionary of recursive implicit types and corresponding terms for this search."""

    private def implicitDictionary =
        initialize(
            myImplicitDictionary,
            myImplicitDictionary := _,
            mutable.Map.empty[Type, (TermRef, tpd.Tree)]
        )

    override def linkBynameImplicit(tpe: Type)(using Context): TermRef =
        """Link a reference to an under-construction implicit for the provided type to its
           defining occurrence via the implicit dictionary, creating a dictionary entry for this
           type if one does not yet exist.

           @param tpe  The type to link.
           @result     The TermRef of the corresponding dictionary entry.
        """
        match implicitDictionary.get(tpe):
        case Some((ref, _)): ref
        case `None`:
            lazyImplicit = newLazyImplicit(tpe)
            ref = lazyImplicit.termRef
            implicitDictionary.put(tpe, (ref, tpd.EmptyTree))
            ref

    override def refBynameImplicit(tpe: Type)(using Context): Type =
        """Look up an implicit dictionary entry by type.

           If present yield the TermRef corresponding to the eventual dictionary entry,
           otherwise NoType.

           @param tpe The type to look up.
           @result    The corresponding TermRef, or NoType if none.
        """
        match implicitDictionary.get(tpe):
        case Some((tp, _)): tp
        case `None`: NoType

    override def defineBynameImplicit(tpe: Type, result: SearchSuccess)(using Context): SearchResult =
        """Define a pending dictionary entry if any.

           If the provided type corresponds to an under-construction by name implicit, then use
           the tree contained in the provided SearchSuccess as its definition, returning an
           updated result referring to dictionary entry. Otherwise return the SearchSuccess
           unchanged.

           @param  tpe    The type for which the entry is to be defined
           @param  result The SearchSuccess corresponding to tpe
           @result        A SearchResult referring to the newly created dictionary entry if tpe
                          is an under-construction by name implicit, the provided result otherwise.
        """
        match implicitDictionary.get(tpe):
        case Some((ref, _)):
            implicitDictionary.put(tpe, (ref, result.tree))
            SearchSuccess(tpd.ref(ref).withSpan(result.tree.span), result.ref, result.level)(
                result.tstate,
                result.gstate
            )
        case `None`: result

    override def emitDictionary(span: Span, result: SearchResult)(using Context): SearchResult =
        """Emit the implicit dictionary at the completion of an implicit search.

           @param span   The position at which the search is elaborated.
           @param result The result of the search prior to substitution of recursive references.
           @result       The elaborated result, comprising the implicit dictionary and a result tree
                         substituted with references into the dictionary.
        """
        if (myImplicitDictionary == None or implicitDictionary.isEmpty): result
        else:
            match result:
            case (failure: SearchFailure): failure
            case (success: SearchSuccess):
                from .tpd import *

                # We might have accumulated dictionary entries for by name implicit arguments
                # which are not in fact used recursively either directly in the outermost result
                # term, or indirectly via other dictionary entries. We prune these out, recursively
                # eliminating entries until all remaining entries are at least transtively referred
                # to in the outermost result term.
                @tailrec def prune(trees: List[Tree], pending: List[(TermRef, Tree)], acc: List[(TermRef, Tree)]): List[(TermRef, Tree)] =
                    match pending:
                    case Nil: acc
                    case ps:
                        val (_ as `in`, out) =
                            ps.partition:
                                case (vref, rhs):
                                    trees.exists: _ =>
                                        _.existsSubTree:
                                            case (id: Ident): id.symbol == vref.symbol
                                            case _: False
                        if (`in`.isEmpty): acc else: prune(`in`.map(_._2) ++ trees, out, `in` ++ acc)

                pruned = prune(List(success.tree), implicitDictionary.map(_._2).toList, Nil)
                myImplicitDictionary := None
                if (pruned.isEmpty): result
                else if (pruned.exists(_._2 == EmptyTree)): NoMatchingImplicitsFailure
                else:
                    # If there are any dictionary entries remaining after pruning, construct a dictionary
                    # class of the form,
                    #
                    # class <dictionary> {
                    #   val $_lazy_implicit_$0 = ...
                    #   ...
                    #   val $_lazy_implicit_$n = ...
                    # }
                    #
                    # Where the RHSs of the $_lazy_implicit_$n are the terms used to populate the dictionary
                    # via defineByNameImplicit.
                    #
                    # The returned search result is then of the form,
                    #
                    # {
                    #   class <dictionary> { ... }
                    #   val $_lazy_implicit_$nn = new <dictionary>
                    #   result.tree // with dictionary references substituted in
                    # }

                    parents = List(defn.ObjectType, defn.SerializableType)

                    classSym =
                        newNormalizedClassSymbol(
                            ctx.owner,
                            LazyImplicitName.fresh().toTypeName,
                            Synthetic | Final,
                            parents,
                            coord = span
                        )

                    vsyms = pruned.map(_._1.symbol)

                    nsyms =
                        vsyms.map(vsym => newSymbol(classSym, vsym.name, EmptyFlags, vsym.info, coord = span).entered)

                    vsymMap = (vsyms `zip` nsyms).toMap

                    def substVsymRefs(t: tpd.Tree, termRefMap: TermRef => Type, identMap: Ident => tpd.Tree): tpd.Tree =
                        new TreeTypeMap(
                            typeMap = new TypeMap:
                                def apply(tp: Type): Type =
                                    match tp:
                                    case (ref: TermRef) if vsymMap.contains(ref.symbol): termRefMap(ref)
                                    case _: mapOver(tp)
                            , treeMap = local:
                                case (id: Ident) if vsymMap.contains(id.symbol): identMap(id)
                                case tree: tree
                        )(t)

                    rhss = pruned.map(_._2)

                    # Substitute dictionary references into dictionary entry RHSs
                    nrhss =
                        rhss.map:
                            substVsymRefs(
                                _,
                                ref => classSym.thisType.select(vsymMap(ref.symbol)),
                                id => tpd.ref(vsymMap(id.symbol))(using ctx.withSource(id.source)).withSpan(id.span)
                            )

                    vdefs =
                        (nsyms `zip` nrhss).map:
                            case (nsym, nrhs): ValDef(nsym.asTerm, nrhs.changeNonLocalOwners(nsym))

                    constr = newConstructor(classSym, Synthetic, Nil, Nil).entered
                    classDef = ClassDef(classSym, DefDef(constr), vdefs)
                    valSym = newLazyImplicit(classSym.typeRef, span)
                    inst = ValDef(valSym, New(classSym.typeRef, Nil))

                    # Substitute dictionary references into outermost result term.
                    res =
                        substVsymRefs(
                            success.tree,
                            ref => valSym.termRef.select(vsymMap(ref.symbol)),
                            id => Select(tpd.ref(valSym), id.name)
                        )

                    blk = Block(classDef :: inst :: Nil, res).withSpan(span)
                    success.copy(tree = blk)(success.tstate, success.gstate)
end SearchRoot
