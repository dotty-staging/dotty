# package dotty.tools
# package dotc
# package typer
from backend.sjs import JSDefinitions
from core import *
from Contexts import *
from Types import *
from Symbols import *
from Names import *
from Decorators import *
from ProtoTypes import *
from Flags import *
from SymDenotations import *
from NameKinds import FlatName
from StdNames import *
from config.Printers import implicits, implicitsDetailed
from ast import untpd, tpd
from Implicits import hasExtMethod, Candidate
from java.util import Timer, TimerTask
from collection import mutable
from cc import isCaptureChecking

trait ImportSuggestions:
    """ This trait defines the method `importSuggestionAddendum` that adds an addendum
        to error messages suggesting additional imports.
    """
    val self: Typer

    inline val MaxSuggestions = 10
    """ The maximal number of suggested imports to make"""

    from tpd import *

    private inline val testOneImplicitTimeOut = 500
    """ Timeout to test a single implicit value as a suggestion, in ms"""

    private def suggestionRoots(using Context) =
        """ A list of TermRefs referring to the roots where suggestions for
            imports of givens or extension methods that might fix a type error
            are searched.

            These roots are the smallest set of objects and packages that includes

             - any object that is a defined in an enclosing scope,
             - any object that is a member of an enclosing class,
             - any enclosing package (including the root package),
             - any object that is a member of a searched object or package,
             - any object or package from which something is imported in an enclosing scope,
             - any package that is nested in a searched package, provided
               the package was accessed in some way previously.

            Excluded from the root set are:

             - Objects that contain `$`s in their name. These have to
               be omitted since they might be inner Java class files which
               cannot be read by the ClassfileParser without crashing.
             - Any members of static parts of Java classes.
             - Any members of the empty package. These should be
               skipped since the empty package often contains unrelated junk files
               that should not be used for suggestions.
             - Any members of the java or java.lang packages. These are
               skipped as an optimization, since they won't contain implicits anyway.
        """
        val seen = mutable.Set[TermRef]()

        # The implicits in `scalajs.js.|` are implementation details and shouldn't be suggested
        def lookInside(root: Symbol)(using Context): Boolean =
            explore:
                if root.`is`(Package): root.isTerm and root.isCompleted
                else:
                    not root.name.`is`(FlatName) and not root.name.lastPart.contains("$") and root.`is`(ModuleVal, butNot = JavaDefined)
                    and not (root.name == nme.raw.BAR and ctx.settings.scalajs.value and root == JSDefinitions.jsdefn.PseudoUnionModule)

        def nestedRoots(site: Type, parentSymbols: Set[Symbol])(using Context): List[Symbol] =
            val seenNames = mutable.Set[Name]()
            site.baseClasses.flatMap: bc =>
                bc.info.decls.filter: dcl =>
                    lookInside(dcl) and not seenNames.contains(dcl.name) and:
                        seenNames += dcl.name
                        True

        def rootsStrictlyIn(ref: Type, parentSymbols: Set[Symbol] = Set())(using Context): List[TermRef] =
            val site = ref.widen
            val refSym = site.typeSymbol
            if parentSymbols.contains(refSym): Nil
            else:
                val nested =  # Don't search the empty package  # As an optimization, don't search java...  # ... or java.lang.  # Don't chase roots that do not exist
                    if refSym.`is`(Package):
                        if refSym == defn.EmptyPackageClass or refSym == defn.JavaPackageClass or refSym == defn.JavaLangPackageClass:
                            Nil
                        else: refSym.info.decls.filter(lookInside)
                    else if refSym.infoOrCompleter.isInstanceOf[StubInfo]: Nil
                    else:
                        if not refSym.`is`(Touched): refSym.ensureCompleted()  # JavaDefined is reliably known only after completion
                        if refSym.`is`(JavaDefined): Nil else: nestedRoots(site, parentSymbols)

                val newParentSymbols = parentSymbols + refSym
                nested.map(mbr => TermRef(ref, mbr.asTerm)).flatMap(rootsIn(_, newParentSymbols)).toList

        def rootsIn(ref: TermRef, parentSymbols: Set[Symbol] = Set())(using Context): List[TermRef] =
            if seen.contains(ref): Nil
            else:
                implicitsDetailed.println(i"search for suggestions in {ref.symbol.fullName}")
                seen += ref
                ref :: rootsStrictlyIn(ref, parentSymbols)

        def rootsOnPath(tp: Type)(using Context): List[TermRef] =
            match tp:
            case (ref: TermRef): rootsIn(ref) ::: rootsOnPath(ref.prefix)
            case _: Nil

        def recur(using Context): List[TermRef] =
            if ctx.owner.exists:
                val defined =
                    if ctx.owner.isClass:
                        if ctx.owner `eq` ctx.outer.owner: Nil else: rootsStrictlyIn(ctx.owner.thisType)
                    else if ctx.scope `eq` ctx.outer.scope: Nil
                    else: ctx.scope.filter(lookInside(_)).flatMap(sym => rootsIn(sym.termRef))

                val info = ctx.importInfoIfImportContext

                val imported =
                    if info `eq` None: Nil
                    else:
                        match info.importSym.info:
                        case ImportType(expr): rootsOnPath(expr.tpe)
                        case _: Nil

                defined ++ imported ++ recur(using ctx.outer)
            else: Nil

        recur
    end suggestionRoots

    private def importSuggestions(pt: Type)(using Context): (List[TermRef], List[TermRef]) =
        """ Given an expected type `pt`, return two lists of TermRefs:

             1. The _fully matching_ given instances that can be completed
                to a full synthesized given term that matches the expected type `pt`.

             2. The _head matching_ given instances, that conform to the
                expected type `pt`, ignoring any dependent implicit arguments.

             If there are no fully matching given instances under (1), and `pt` is
             a view prototype of a selection of the form `T ?=>? { name: ... }`,
             return instead a list of all possible references to extension methods named
             `name` that are applicable to `T`.
        """
        val allotted = ctx.run.nn.importSuggestionBudget
        if allotted <= 1: return (Nil, Nil)
        val timer = new Timer
        implicits.println(i"looking for import suggestions, timeout = {allotted}ms")
        val start = System.currentTimeMillis()
        val deadLine = start + allotted

        # Candidates that are already available without explicit import because they
        # are already provided by the context (imported or inherited) or because they
        # are in the implicit scope of `pt`.
        lazy val alreadyAvailableCandidates: Set[Symbol] =
            val wildProto = wildApprox(pt)
            val contextualCandidates = ctx.implicits.eligible(wildProto)
            val implicitScopeCandidates = ctx.run.nn.implicitScope(wildProto).eligible
            val allCandidates = contextualCandidates ++ implicitScopeCandidates
            allCandidates.map(_.implicitRef.underlyingRef.symbol).toSet

        def testContext(): Context = ctx.fresh.retractMode(Mode.ImplicitsEnabled).setExploreTyperState()

        def shallowTest(ref: TermRef): Boolean =
            """ Test whether the head of a given instance matches the expected type `pt`,
                ignoring any dependent implicit arguments.
            """
            System.currentTimeMillis < deadLine and inContext(testContext()):
                def test(pt: Type): Boolean =
                    match pt:
                    case ViewProto(argType, OrType(rt1, rt2)):
                        # Union types do not constrain results, since comparison with a union
                        # type on the right might lose information. See ProtoTypes.disregardProto.
                        # To regain precision, test both sides separately.
                        test(ViewProto(argType, rt1)) or test(ViewProto(argType, rt2))
                    case (pt: ViewProto): pt.isMatchedBy(ref, keepConstraint = False)
                    case _: normalize(ref, pt) <:< pt

                test(pt)

        def deepTest(ref: TermRef): Boolean =
            """ Test whether a full given term can be synthesized that matches
                the expected type `pt`.
            """
            System.currentTimeMillis < deadLine and:
                val task =
                    new TimerTask:
                        def run() =
                            implicits.println(i"Cancelling test of {ref} when making suggestions for error in {ctx.source}")
                            ctx.run.nn.isCancelled := True

                val span = ctx.owner.srcPos.span
                val (expectedType, argument, kind) =
                    match pt:
                    case ViewProto(argType, resType):
                        (resType, untpd.Ident(ref.name).withSpan(span).withType(argType), if hasExtMethod(ref, resType): Candidate.Extension else: Candidate.Conversion)
                    case _: (pt, EmptyTree, Candidate.Value)
                val candidate = Candidate(ref, kind, 0)
                try:
                    timer.schedule(task, testOneImplicitTimeOut)
                    typedImplicit(candidate, expectedType, argument, span)(using testContext()).isSuccess
                finally:
                    val run = ctx.run.nn
                    if task.cancel(): #[ timer task has not run yet ]# assert(not run.isCancelled)
                    else:
                        while not run.isCancelled: ()  # wait until timer task has run to completion
                        run.isCancelled := False
        end deepTest

        def extensionMethod(site: TermRef, name: TermName, argType: Type): Option[TermRef] =
            site.member(name).alternatives.map(mbr => TermRef(site, mbr.symbol)).filter(ref => ctx.typer.isApplicableExtensionMethod(ref, argType)).headOption
        """ Optionally, an extension method reference `site.name` that is
            applicable to `argType`.
        """

        try:
            val roots = suggestionRoots.filterNot(root => defn.rootImportTypes.exists(_.symbol == root.symbol))

            # don't suggest things that are imported by default

            def extensionImports =
                match pt:
                case ViewProto(argType, SelectionProto(name: TermName, _, _, _, _)):
                    roots.flatMap(extensionMethod(_, name, argType))
                case _: Nil

            # filter whether the head of the implicit can match

            # partition into full matches and head matches
            match roots.flatMap(_ => _.implicitMembers.filter(ref => not alreadyAvailableCandidates(ref.symbol) and shallowTest(ref))).partition(deepTest):
            case (Nil, partials): (extensionImports, partials)
            case givenImports: givenImports
        except Exception as ex:
            if ctx.settings.Ydebug.value:
                println("caught exception when searching for suggestions")
                ex.printStackTrace()
            (Nil, Nil)
        finally:
            timer.cancel()
            reduceTimeBudget(((System.currentTimeMillis() - start) `min` Int.MaxValue).toInt)
    end importSuggestions

    private def reduceTimeBudget(used: Int)(using Context) =
        """ Reduce next timeout for import suggestions by the amount of time it took
            for current search, but never less than to half of the previous budget.
        """
        val run = ctx.run.nn
        run.importSuggestionBudget :=
            (run.importSuggestionBudget - used) `max` (run.importSuggestionBudget / 2)

    extension (refs: List[(TermRef, String)]):
        def distinctRefs(using Context): List[TermRef] =
            """ The `ref` parts of this list of pairs, discarding subsequent elements that
                have the same String part. Elements are sorted by their String parts.
            """
            val buf = new mutable.ListBuffer[TermRef]
            var last := ""
            for (ref, str) in refs:
                if last != str:
                    buf += ref
                    last := str
            buf.toList

    extension (refs: List[TermRef]):
        def best(n: Int)(using Context): List[TermRef] =
            """ The best `n` references in `refs`, according to `compare`
                `compare` is a partial order. If there's a tie, we take elements
                in the order thy appear in the list.
            """
            val top = new Array[TermRef](n)
            var filled := 0
            val rest = new mutable.ListBuffer[TermRef]
            val noImplicitsCtx = ctx.retractMode(Mode.ImplicitsEnabled)
            for ref in refs:
                var i := 0
                var diff := 0
                while i < filled and diff == 0:
                    diff := compare(ref, top(i), preferGeneral = True)(using noImplicitsCtx)
                    if diff > 0:
                        rest += top(i)
                        top(i) := ref
                    i += 1
                if diff == 0 and filled < n:
                    top(filled) := ref
                    filled += 1
                else if diff <= 0: rest += ref
            val remaining = if filled < n and rest.nonEmpty: rest.toList.best(n - filled) else: Nil
            top.take(filled).toList ++ remaining

    #end best  TODO: re-enable with new syntax

    override def importSuggestionAddendum(pt: Type)(using Context): String =
        """ An addendum to an error message where the error might be fixed
            by some implicit value of type `pt` that is however not found.
            The addendum suggests given imports that might fix the problem.
            If there's nothing to suggest, an empty string is returned.
        """
        if isCaptureChecking: return ""  # it's too late then to look for implicits
        val (fullMatches, headMatches) = importSuggestions(pt)(using ctx.fresh.setExploreTyperState())
        implicits.println(i"suggestions for {pt} in {ctx.owner} = ({fullMatches}%, %, {headMatches}%, %)")
        val (suggestedRefs, help) =
            if fullMatches.nonEmpty: (fullMatches, "fix") else: (headMatches, "make progress towards fixing")

        def importString(ref: TermRef): String =
            val imported =
                if ref.symbol.`is`(ExtensionMethod): s"{ctx.printer.toTextPrefixOf(ref).show}{ref.symbol.name}"
                else: ref.showRef

            s"  import {imported}"

        val suggestions =  # must be a real import with `.`  # sort first alphabetically for stability  # TermRefs might be different but generate the same strings  # take MaxSuggestions best references according to specificity
            suggestedRefs.zip(suggestedRefs.map(importString)).filter((ref, str) => str.contains(".")).sortBy(_._2).distinctRefs.best(MaxSuggestions).map:
                importString

        if suggestions.isEmpty: ""
        else:
            val fix = if suggestions.tail.isEmpty: "The following import" else: "One of the following imports"
            i"\n         |\n         |{fix} might {help} the problem:\n         |\n         |{suggestions}%\n%\n         |\n         |"
    end importSuggestionAddendum
end ImportSuggestions
