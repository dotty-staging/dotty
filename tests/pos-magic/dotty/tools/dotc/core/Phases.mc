# package dotty.tools
# package dotc
# package core
from .Periods import *
from .Contexts import *
from .DenotTransformers import *
from .Denotations import *
from .Decorators import *
from .config.Printers import config
from scala.collection.mutable import ListBuffer
from .dotty.tools.dotc.transform.MegaPhase import *
from .dotty.tools.dotc.transform import *
from .parsing.ParserPhase import Parser
from .printing import XprintMode
from .typer import TyperPhase, RefChecks
from .cc import CheckCaptures
from .typer.ImportInfo import withRootImports
from .ast import tpd, untpd
from scala.annotation.internal import sharable
from scala.compiletime import uninitialized

object Phases:
    class DenotTransformerInfo(val transformer: DenotTransformer, val transformerPeriod: Period, val resultPeriod: Period, val isIdentity: Boolean, val lastPhaseId: PhaseId, val nextNonIdentity: PhaseId)
    """ A linked denotation transformer, as `SingleDenotation.current` sees it. Periods are of `NoRunId`.

        @param transformerPeriod the phases of the transformer's phase: the context's period while it transforms
        @param resultPeriod      the validity of a new version that the transformer returns
        @param isIdentity        the transformer is an `IdentityDenotTransformer`: transforming returns the argument
        @param lastPhaseId       `transformer.lastPhaseId`
        @param nextNonIdentity   the first linked transformer at or after this one that is not an identity
                                 (`phases.length` if none)
    """

    inline def phaseOf(id: PhaseId)(using Context): Phase = ctx.base.phases(id)

    @sharable object NoPhase extends Phase:
        override def exists: Boolean = False
        def phaseName: String = "<no phase>"
        #[protected]# def run(using Context): Unit = unsupported("run")
        def transform(ref: SingleDenotation)(using Context): SingleDenotation = unsupported("transform")

    trait PhasesBase:
        val self: ContextBase
        # drop NoPhase at beginning
        open def allPhases: Array[Phase] = (if (fusedPhases.nonEmpty): fusedPhases else: phases).tail
        private var myRecheckPhaseIds: Long := 0

        open def recheckPhaseIds: Long = myRecheckPhaseIds
        """ A bitset of the ids of the phases extending `transform.Recheck`.
            Recheck phases must have id 63 or less.
        """

        open def recordRecheckPhase(phase: Recheck): Unit =
            id = phase.id
            assert(id < 64, s"Recheck phase with id {id} outside range 0..63, cannot use Long bits encoding")
            myRecheckPhaseIds |= (1: Long) << id

        object SomePhase extends Phase:
            def phaseName: String = "<some phase>"
            #[protected]# def run(using Context): Unit = unsupported("run")

        open class TerminalPhase extends DenotTransformer:
            """ A sentinel transformer object"""
            open def phaseName: String = "terminal"
            #[protected]# open def run(using Context): Unit = unsupported("run")

            open def transform(ref: SingleDenotation)(using Context): SingleDenotation =
                unsupported("transform")

            override open def lastPhaseId(using Context): PhaseId = id

        def phasePlan: List[List[Phase]] = self.phasesPlan
        def setPhasePlan(phasess: List[List[Phase]]): Unit = self.phasesPlan := phasess

        def fusePhases(phasess: List[List[Phase]], phasesToSkip: List[String], stopBeforePhases: List[String], YCheckAfter: List[String])(using Context): List[Phase] =
            """ Squash TreeTransform's belonging to same sublist to a single TreeTransformer
               Each TreeTransform gets own period,
               whereas a combined TreeTransformer gets period equal to union of periods of it's TreeTransforms
            """
            val fusedPhases: ListBuffer[Phase] = ListBuffer.empty
            var prevPhases: Set[String] := Set.empty
            var stop := False

            def isEnabled(p: Phase): Boolean =
                not stop and not stopBeforePhases.contains(p.phaseName) and not phasesToSkip.contains(p.phaseName)
                and p.isEnabled

            filteredPhases =
                phasess.map: _ =>
                    _.filter: p =>
                        try: isEnabled(p)
                        finally: stop |= stopBeforePhases.contains(p.phaseName)

            var i := 0
            while (i < filteredPhases.length):
                if (filteredPhases(i).nonEmpty):  #could be empty due to filtering
                    filteredPhaseBlock = filteredPhases(i)

                    phaseToAdd =
                        if (filteredPhaseBlock.length > 1):
                            for phase in filteredPhaseBlock:
                                match phase:
                                case (p: MiniPhase):
                                    unmetRequirements = p.runsAfterGroupsOf &~ prevPhases
                                    assert(
                                        unmetRequirements.isEmpty,
                                        s"{phase.phaseName} requires {unmetRequirements.mkString(", ")} to be in different TreeTransformer"
                                    )
                                case _: assert(False, s"Only tree transforms can be fused, {phase.phaseName} can not be fused")
                            superPhase = new MegaPhase(filteredPhaseBlock.asInstanceOf[List[MiniPhase]].toArray)
                            prevPhases ++= filteredPhaseBlock.map(_.phaseName)
                            superPhase
                        else:
                            # block of a single phase, no fusion
                            phase = filteredPhaseBlock.head
                            prevPhases += phase.phaseName
                            phase

                    fusedPhases += phaseToAdd
                    shouldAddYCheck = filteredPhases(i).exists(_.isCheckable) and YCheckAfter.containsPhase(phaseToAdd)
                    if (shouldAddYCheck):
                        checker = new TreeChecker
                        fusedPhases += checker
                i += 1
            fusedPhases.toList

        def usePhases(phasess: List[Phase], runCtx: FreshContext, fuse: Boolean = True): Unit =
            """ Use the following phases in the order they are given.
                The list should never contain NoPhase.
                if fusion is enabled, phases in same subgroup will be fused to single phase.
            """
            myRecheckPhaseIds := (0: Long)
            flatPhases = collection.mutable.ArrayBuilder.make[Phase]
            flatPhases += NoPhase
            phasess.foreach:
                case (p: MegaPhase): flatPhases ++= p.miniPhases
                case p: flatPhases += p
            flatPhases += new TerminalPhase
            phases := flatPhases.result()
            setSpecificPhases()
            var phasesAfter: Set[String] := Set.empty
            nextDenotTransformerId := new Array[Int](phases.length)
            var phaseId: PhaseId := 0

            def nextPhaseId =
                phaseId += 1
                phaseId  # starting from 1 as NoPhase is 0

            def checkRequirements(p: Phase) =
                unmetPrecedeRequirements = p.runsAfter -- phasesAfter
                assert(
                    unmetPrecedeRequirements.isEmpty,
                    s"phase {p} has unmet requirement: {unmetPrecedeRequirements.mkString(", ")} should precede this phase"
                )
                phasesAfter += p.phaseName

            var i := 0
            while (i < phasess.length):
                phase = phasess(i)
                match phase:
                case (p: MegaPhase):
                    miniPhases = p.miniPhases
                    for phase in miniPhases:
                        checkRequirements(phase)
                        # Given phases a chance to initialize state based on the run context.
                        #
                        # `phase.initContext` should be called before `phase.init` as the later calls abstract methods
                        # `changesMembers` and `changeParents` which may depend on the run context.
                        #
                        # See `PostTyper.changeParents`
                        phase.initContext(runCtx)
                        phase.init(self, nextPhaseId)
                    p.init(self, miniPhases.head.id, miniPhases.last.id)
                case _:
                    # See comment above about the ordering of the two calls.
                    phase.initContext(runCtx)
                    phase.init(self, nextPhaseId)
                    checkRequirements(phase)
                i += 1
            phases.last.init(self, nextPhaseId)  # init terminal phase
            i := phases.length
            var lastTransformerId := i
            while (i > 0):
                i -= 1
                phase = phases(i)
                match phase:
                case (_: DenotTransformer): lastTransformerId := i
                case _: ()
                nextDenotTransformerId(i) := lastTransformerId
            computeDenotTransformers()(using runCtx)
            if (fuse): self.fusedPhases := (NoPhase :: phasess).toArray else: self.fusedPhases := self.phases
            if myCheckCapturesPhase.exists: myCheckCapturesPhaseId := myCheckCapturesPhase.id
            config.println(s"Phases = {phases.toList}")
            config.println(s"nextDenotTransformerId = {nextDenotTransformerId.toList}")

        open def unlinkPhaseAsDenotTransformer(phase: Phase)(using Context) =
            """ Unlink `phase` from Denot transformer chain. This means that
                any denotation transformer defined by the phase will not be executed.
            """
            for i in 0 `until` nextDenotTransformerId.length:
                if nextDenotTransformerId(i) == phase.id:
                    nextDenotTransformerId(i) := nextDenotTransformerId(phase.id + 1)
            computeDenotTransformers()  # lastPhaseId depends on nextDenotTransformerId

        private def computeDenotTransformers()(using Context): Unit =
            """ Recompute `denotTransformers` from the current plan"""
            denotTransformers := new Array[DenotTransformerInfo](phases.length)
            var nextNonIdentity := phases.length
            var id := phases.length - 1
            while id >= 0:
                match phases(id):
                case (transformer: DenotTransformer) if nextDenotTransformerId(id) == id:  # linked
                    isIdentity = transformer.isInstanceOf[IdentityDenotTransformer]
                    if not isIdentity: nextNonIdentity := id
                    denotTransformers(id) :=
                        DenotTransformerInfo(
                            transformer,
                            transformerPeriod = Period(NoRunId, transformer.start, transformer.end),
                            resultPeriod = Period(NoRunId, id + 1, transformer.lastPhaseId),
                            isIdentity,
                            transformer.lastPhaseId,
                            nextNonIdentity
                        )
                case _: ()
                id -= 1

        private var myParserPhase: Phase := uninitialized
        private var myTyperPhase: Phase := uninitialized
        private var myPostTyperPhase: Phase := uninitialized
        private var mySbtExtractDependenciesPhase: Phase := uninitialized
        private var mySbtExtractAPIPhase: Phase := uninitialized
        private var myPicklerPhase: Phase := uninitialized
        private var mySetRootTreePhase: Phase := uninitialized
        private var mySpecializeInlineTraitsPhase: Phase := uninitialized
        private var myDesugarSpecializedTraitsPhase: Phase := uninitialized
        private var myInliningPhase: Phase := uninitialized
        private var myStagingPhase: Phase := uninitialized
        private var mySplicingPhase: Phase := uninitialized
        private var myFirstTransformPhase: Phase := uninitialized
        private var myCollectNullableFieldsPhase: Phase := uninitialized
        private var myRefChecksPhase: Phase := uninitialized
        private var myPatmatPhase: Phase := uninitialized
        private var myElimRepeatedPhase: Phase := uninitialized
        private var myElimByNamePhase: Phase := uninitialized
        private var myElimOpaquePhase: Phase := uninitialized
        private var myExtensionMethodsPhase: Phase := uninitialized
        private var myExplicitOuterPhase: Phase := uninitialized
        private var myGettersPhase: Phase := uninitialized
        private var myErasurePhase: Phase := uninitialized
        private var myElimErasedValueTypePhase: Phase := uninitialized
        private var myLambdaLiftPhase: Phase := uninitialized
        private var myMixinPhase: Phase := uninitialized
        private var myCountOuterAccessesPhase: Phase := uninitialized
        private var myFlattenPhase: Phase := uninitialized
        private var myCheckCapturesPhase: Phase := uninitialized
        private var myCheckCapturesPhaseId: PhaseId := -2
        # -1 means undefined, 0 means NoPhase, we make sure that we don't get a false hit
        # if ctx.phaseId is either of these.

        def parserPhase: Phase = myParserPhase
        def typerPhase: Phase = myTyperPhase
        def postTyperPhase: Phase = myPostTyperPhase
        def sbtExtractDependenciesPhase: Phase = mySbtExtractDependenciesPhase
        def sbtExtractAPIPhase: Phase = mySbtExtractAPIPhase
        def picklerPhase: Phase = myPicklerPhase
        def setRootTreePhase: Phase = mySetRootTreePhase
        def specializeInlineTraitsPhase: Phase = mySpecializeInlineTraitsPhase
        def desugarSpecializedTraitsPhase: Phase = myDesugarSpecializedTraitsPhase
        def inliningPhase: Phase = myInliningPhase
        def stagingPhase: Phase = myStagingPhase
        def splicingPhase: Phase = mySplicingPhase
        def firstTransformPhase: Phase = myFirstTransformPhase
        def collectNullableFieldsPhase: Phase = myCollectNullableFieldsPhase
        def refchecksPhase: Phase = myRefChecksPhase
        def patmatPhase: Phase = myPatmatPhase
        def elimRepeatedPhase: Phase = myElimRepeatedPhase
        def elimByNamePhase: Phase = myElimByNamePhase
        def elimOpaquePhase: Phase = myElimOpaquePhase
        def extensionMethodsPhase: Phase = myExtensionMethodsPhase
        def explicitOuterPhase: Phase = myExplicitOuterPhase
        def gettersPhase: Phase = myGettersPhase
        def erasurePhase: Phase = myErasurePhase
        def elimErasedValueTypePhase: Phase = myElimErasedValueTypePhase
        def mixinPhase: Phase = myMixinPhase
        def lambdaLiftPhase: Phase = myLambdaLiftPhase
        def countOuterAccessesPhase = myCountOuterAccessesPhase
        def flattenPhase: Phase = myFlattenPhase
        def checkCapturesPhase: Phase = myCheckCapturesPhase
        def checkCapturesPhaseId: PhaseId = myCheckCapturesPhaseId

        private def setSpecificPhases() =
            def phaseOfClass(pclass: Class[?]) = phases.find(pclass.isInstance).getOrElse(NoPhase)
            myParserPhase := phaseOfClass(classOf[Parser])
            myTyperPhase := phaseOfClass(classOf[TyperPhase])
            myPostTyperPhase := phaseOfClass(classOf[PostTyper])
            mySbtExtractDependenciesPhase := phaseOfClass(classOf[sbt.ExtractDependencies])
            mySbtExtractAPIPhase := phaseOfClass(classOf[sbt.ExtractAPI])
            mySetRootTreePhase := phaseOfClass(classOf[SetRootTree])
            myPicklerPhase := phaseOfClass(classOf[Pickler])
            mySpecializeInlineTraitsPhase := phaseOfClass(classOf[SpecializeInlineTraits])
            myDesugarSpecializedTraitsPhase := phaseOfClass(classOf[DesugarSpecializedTraits])
            myInliningPhase := phaseOfClass(classOf[Inlining])
            myStagingPhase := phaseOfClass(classOf[Staging])
            mySplicingPhase := phaseOfClass(classOf[Splicing])
            myFirstTransformPhase := phaseOfClass(classOf[FirstTransform])
            myCollectNullableFieldsPhase := phaseOfClass(classOf[CollectNullableFields])
            myRefChecksPhase := phaseOfClass(classOf[RefChecks])
            myElimRepeatedPhase := phaseOfClass(classOf[ElimRepeated])
            myElimByNamePhase := phaseOfClass(classOf[ElimByName])
            myElimOpaquePhase := phaseOfClass(classOf[ElimOpaque])
            myExtensionMethodsPhase := phaseOfClass(classOf[ExtensionMethods])
            myErasurePhase := phaseOfClass(classOf[Erasure])
            myElimErasedValueTypePhase := phaseOfClass(classOf[ElimErasedValueType])
            myPatmatPhase := phaseOfClass(classOf[PatternMatcher])
            myMixinPhase := phaseOfClass(classOf[Mixin])
            myLambdaLiftPhase := phaseOfClass(classOf[LambdaLift])
            myCountOuterAccessesPhase := phaseOfClass(classOf[CountOuterAccesses])
            myFlattenPhase := phaseOfClass(classOf[Flatten])
            myExplicitOuterPhase := phaseOfClass(classOf[ExplicitOuter])
            myGettersPhase := phaseOfClass(classOf[Getters])
            myCheckCapturesPhase := phaseOfClass(classOf[CheckCaptures])

        def isAfterTyper(phase: Phase): Boolean = phase.id > typerPhase.id

        def isAfterInlining(phase: Phase): Boolean =
            inliningPhase != NoPhase and phase.id > inliningPhase.id

        def isTyper(phase: Phase): Boolean = phase.id == typerPhase.id

    abstract class Phase:
        def phaseName: String
        """ A name given to the `Phase` that can be used to debug the compiler. For
            instance, it is possible to print trees after a given phase using:

            ```bash
            $ ./bin/scalac -Vprint:<phaseNameHere> sourceFile.scala
            ```
        """

        open def isEnabled(using Context): Boolean = True
        """ This property is queried when phases are first assembled.
            If it is false, the phase will be dropped from the set of phases to traverse.
        """

        open def isRunnable(using Context): Boolean =
            """ This property is queried before a phase is run.
                If it is false, the phase is skipped.
            """
            not ctx.reporter.hasErrors

        # TODO: This might test an unintended condition.
        # To find out whether any errors have been reported during this
        # run one calls `errorsReported`, not `hasErrors`.
        # But maybe changing this would prevent useful phases from running?

        open def exists: Boolean = True
        """ True for all phases except NoPhase"""

        open def relaxedTyping: Boolean = False
        """ If set, allow missing or superfluous arguments in applications
            and type applications.
        """

        open def allowsImplicitSearch: Boolean = False
        """ If set, implicit search is enabled"""

        open def runsAfter: Set[String] = Set.empty
        """ List of names of phases that should precede this phase"""

        open def subPhases: List[Run.SubPhase] = Nil
        """ for purposes of progress tracking, overridden in TyperPhase"""

        def traversals: Int = if subPhases.isEmpty: 1 else: subPhases.length

        open def skipIfJava(using Context): Boolean = True
        """ skip the phase for a Java compilation unit, may depend on -Xjava-tasty"""

        def isAfterLastJavaPhase(using Context): Boolean =
            # With `-Xjava-tasty` nominally the final phase is expected be ExtractAPI,
            # otherwise drop Java sources at the end of TyperPhase.
            # Checks if the last Java phase is before this phase,
            # which always fails if the terminal phase is before lastJavaPhase.
            lastJavaPhase = if ctx.settings.XjavaTasty.value: sbtExtractAPIPhase else: typerPhase
            lastJavaPhase <= self

        #[protected]# def run(using Context): Unit
        """Run for each compilation unit by `runOn`.
           @pre `isRunnable` returns true
        """

        open def runOn(units: List[CompilationUnit])(using runCtx: Context): List[CompilationUnit] =
            """ @pre `isRunnable` returns true"""
            buf = List.newBuilder[CompilationUnit]
            # Test that we are in a state where we need to check if the phase should be skipped for a java file,
            # this prevents checking the expensive `unit.typedAsJava` unnecessarily.
            doCheckJava = skipIfJava and not isAfterLastJavaPhase
            for unit in units:
                ctx.profiler.onUnit(self, unit):
                    witness val unitCtx: Context =
                        runCtx.fresh.setPhase(self.start).setCompilationUnit(unit).withRootImports

                    previousTyperState = unitCtx.typerState.snapshot()
                    if ctx.run.enterUnit(unit):
                        try:
                            if doCheckJava and unit.typedAsJava: () else: run
                            buf += unitCtx.compilationUnit
                        except Throwable as _ex_ :
                            match _ex_ :
                            case (_: CompilationUnit.SuspendException): #[ this unit will be run again in `Run#compileSuspendedUnits` ]# unitCtx.typerState.resetTo(previousTyperState)
                            case (ex: Exception) if not ctx.run.enrichedErrorMessage:
                                println(ctx.run.enrichErrorMessage(s"unhandled exception while running {phaseName} on {unit}"))
                                raise ex
                            case _: raise
                        finally: ctx.run.advanceUnit()
            res = buf.result()
            ctx.run.nn.checkSuspendedUnits(res)
            res
        end runOn

        open def show(tree: untpd.Tree)(using Context): String =
            """ Convert a compilation unit's tree to a string; can be overridden"""
            tree.show(using ctx.withProperty(XprintMode, Some(())))

        open def description: String = phaseName

        open def isCheckable: Boolean = True
        """ Output should be checkable by TreeChecker"""

        open def checkPostCondition(tree: tpd.Tree)(using Context): Unit = ()
        """ Check what the phase achieves, to be called at any point after it is finished."""

        open def isTyper: Boolean = False
        """ Is this phase the standard typerphase? True for TyperPhase, but
            not for other first phases (such as FromTasty or Parser). The predicate
            is tested in some places that perform checks and corrections. It's
            different from ctx.isAfterTyper (and cheaper to test).
        """

        open def changesMembers: Boolean = False
        """ Can this transform create or delete non-private members?"""

        open def changesParents: Boolean = False
        """ Can this transform change the parents of a class?"""

        open def changesBaseTypes: Boolean = changesParents
        """ Can this transform change the base types of a type?"""

        open def initContext(ctx: FreshContext): Unit = ()

        open def printingContext(ctx: Context): Context = ctx
        """ A hook that allows to transform the usual context passed to the function
            that prints a compilation unit after a phase
        """

        private var myPeriod: Period := Nowhere
        private var myBase: ContextBase := uninitialized
        private var myErasedTypes := False
        private var myFlatClasses := False
        private var myRefChecked := False
        private var myLambdaLifted := False
        private var myPatternTranslated := False
        private var mySameMembersStartId := NoPhaseId
        private var mySameParentsStartId := NoPhaseId
        private var mySameBaseTypesStartId := NoPhaseId

        open def id: PhaseId = myPeriod.firstPhaseId
        """ The sequence position of this phase in the given context where 0
           is reserved for NoPhase and the first real phase is at position 1.
           -1 if the phase is not installed in the context.
        """

        open def period: Period = myPeriod
        open def start: PhaseId = myPeriod.firstPhaseId
        open def end: PhaseId = myPeriod.lastPhaseId
        def erasedTypes: Boolean = myErasedTypes  # Phase is after erasure
        def flatClasses: Boolean = myFlatClasses  # Phase is after flatten
        def refChecked: Boolean = myRefChecked  # Phase is after RefChecks
        def lambdaLifted: Boolean = myLambdaLifted  # Phase is after LambdaLift
        def patternTranslated: Boolean = myPatternTranslated  # Phase is after PatternMatcher
        def sameMembersStartId: PhaseId = mySameMembersStartId
        # id of first phase where all symbols are guaranteed to have the same members as in this phase
        def sameParentsStartId: PhaseId = mySameParentsStartId
        # id of first phase where all symbols are guaranteed to have the same parents as in this phase
        def sameBaseTypesStartId: PhaseId = mySameBaseTypesStartId

        # id of first phase where all symbols are guaranteed to have the same base tpyes as in this phase

        #[protected[Phases]]# def init(base: ContextBase, start: PhaseId, end: PhaseId): Unit =
            if (start >= FirstPhaseId):
                assert(myPeriod == Nowhere, s"phase {self} has already been used once; cannot be reused")
            assert(start <= MaxPossiblePhaseId, s"Too many phases, Period bits overflow")
            myBase := base
            myPeriod := Period(NoRunId, start, end)
            myErasedTypes := prev.getClass == classOf[Erasure] or prev.erasedTypes
            myFlatClasses := prev.getClass == classOf[Flatten] or prev.flatClasses
            myRefChecked := prev.getClass == classOf[RefChecks] or prev.refChecked
            myLambdaLifted := prev.getClass == classOf[LambdaLift] or prev.lambdaLifted
            myPatternTranslated := prev.getClass == classOf[PatternMatcher] or prev.patternTranslated
            mySameMembersStartId := if (changesMembers): id else: prev.sameMembersStartId
            mySameParentsStartId := if (changesParents): id else: prev.sameParentsStartId
            mySameBaseTypesStartId := if (changesBaseTypes): id else: prev.sameBaseTypesStartId

        #[protected[Phases]]# def init(base: ContextBase, id: PhaseId): Unit = init(base, id, id)
        def <=(that: Phase): Boolean = exists and id <= that.id
        def prev: Phase = if (id > FirstPhaseId): myBase.phases(start - 1) else: NoPhase
        def megaPhase(using Context): Phase = ctx.base.fusedContaining(self)
        def next: Phase = if (hasNext): myBase.phases(end + 1) else: NoPhase
        def hasNext: Boolean = start >= FirstPhaseId and end + 1 < myBase.phases.length
        def iterator: Iterator[Phase] = Iterator.iterate(self)(_.next) `takeWhile` (_.hasNext)

        def monitor(doing: String)(body: Context ?=> Unit)(using Context): Boolean =
            """ Cancellable region, if not cancelled, run the body in the context of the current compilation unit.
               Enrich crash messages.
            """
            ctx.run.enterUnit(ctx.compilationUnit) and:
                try:
                    body
                    True
                except Throwable as _ex_ :
                    match _ex_ :
                    case (ex: Exception) if not ctx.run.enrichedErrorMessage:
                        report.echo(ctx.run.enrichErrorMessage(s"exception occurred while {doing} {ctx.compilationUnit}"))
                        raise ex
                    case _: raise
                finally: ctx.run.advanceUnit()

        inline def runSubPhase[T](id: Run.SubPhase)(inline body: (Run.SubPhase, Context) ?=> T)(using Context): T =
            witness val given_SubPhase: Run.SubPhase = id
            try: body
            finally: ctx.run.enterNextSubphase()

        def cancellable(body: Context ?=> Unit)(using Context): Boolean =
            """ Do not run if compile progress has been cancelled"""
            if ctx.run.enterRegion():
                body
                True
            else: False

        override open def toString: String = phaseName

    def parserPhase(using Context): Phase = ctx.base.parserPhase
    def typerPhase(using Context): Phase = ctx.base.typerPhase
    def postTyperPhase(using Context): Phase = ctx.base.postTyperPhase
    def sbtExtractDependenciesPhase(using Context): Phase = ctx.base.sbtExtractDependenciesPhase
    def sbtExtractAPIPhase(using Context): Phase = ctx.base.sbtExtractAPIPhase
    def picklerPhase(using Context): Phase = ctx.base.picklerPhase
    def specializeInlineTraitsPhase(using Context): Phase = ctx.base.specializeInlineTraitsPhase
    def desugarSpecializedTraitsPhase(using Context): Phase = ctx.base.desugarSpecializedTraitsPhase
    def inliningPhase(using Context): Phase = ctx.base.inliningPhase
    def stagingPhase(using Context): Phase = ctx.base.stagingPhase
    def splicingPhase(using Context): Phase = ctx.base.splicingPhase
    def firstTransformPhase(using Context): Phase = ctx.base.firstTransformPhase
    def refchecksPhase(using Context): Phase = ctx.base.refchecksPhase
    def elimRepeatedPhase(using Context): Phase = ctx.base.elimRepeatedPhase
    def elimByNamePhase(using Context): Phase = ctx.base.elimByNamePhase
    def elimOpaquePhase(using Context): Phase = ctx.base.elimOpaquePhase
    def extensionMethodsPhase(using Context): Phase = ctx.base.extensionMethodsPhase
    def explicitOuterPhase(using Context): Phase = ctx.base.explicitOuterPhase
    def gettersPhase(using Context): Phase = ctx.base.gettersPhase
    def erasurePhase(using Context): Phase = ctx.base.erasurePhase
    def elimErasedValueTypePhase(using Context): Phase = ctx.base.elimErasedValueTypePhase
    def mixinPhase(using Context): Phase = ctx.base.mixinPhase
    def lambdaLiftPhase(using Context): Phase = ctx.base.lambdaLiftPhase
    def flattenPhase(using Context): Phase = ctx.base.flattenPhase
    def checkCapturesPhase(using Context): Phase = ctx.base.checkCapturesPhase
    def checkCapturesPhaseId(using Context): PhaseId = ctx.base.checkCapturesPhaseId
    def unfusedPhases(using Context): Array[Phase] = ctx.base.phases

    private def replace(oldPhaseClass: Class[? <: Phase], newPhases: Phase => List[Phase], current: List[List[Phase]]): List[List[Phase]] =
        """ Replace all instances of `oldPhaseClass` in `current` phases
            by the result of `newPhases` applied to the old phase.
        """
        current.map:
            _.flatMap(phase => if (oldPhaseClass.isInstance(phase)): newPhases(phase) else: phase :: Nil)
