# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
from .Periods import *
from .Names import *
from .Scopes import *
from .Flags import *
from .Decorators import *
from .Contexts import *
from .Phases import *
from .SymDenotations import *
from .Denotations import *
from .printing.Texts import *
from .printing import Printer
from .Types import *
from .util.Spans import *
from .DenotTransformers import *
from .StdNames import *
from .NameOps import *
from .NameKinds import LazyImplicitName, QualifiedNameKind
from .Annotations import Annotation
from .ast import *
from .tpd import *
from .Constants import Constant
from .Variances import Variance
from .reporting import Message
from .collection import mutable
from .io import AbstractFile
from .util import SourceFile, NoSource, Property, SourcePosition, SrcPos, EqHashMap, WrappedSourceFile
from scala.annotation.internal import sharable
from .config.Printers import typr
from scala.compiletime import uninitialized
from .dotty.tools.tasty import TastyVersion
from scala.reflect import ClassTag

object Symbols extends SymUtils:
    witness def eqSymbol: CanEqual[Symbol, Symbol] = CanEqual.derived

    val Ids: Property.Key[Array[String]] = new Property.Key
    """ Tree attachment containing the identifiers in a tree as a sorted array"""

    class Symbol #[private[Symbols]]# (private var myCoord: Coord, val id: Int, open val nestingLevel: Int) extends ParamInfo, SrcPos, printing.Showable:
        """ A Symbol represents a Scala definition/declaration or a package.
            @param myCoord The coordinates of the symbol (a position or an index)
            @param id     A unique identifier of the symbol (unique per ContextBase)
        """
        type ThisName <: Name
        #assert(id != 723)

        def coord: Coord = myCoord

        private[core] def coord_=(c: Coord): Unit =
            """ Set the coordinate of this class, this is only useful when the coordinate is
                not known at symbol creation. This is the case for root symbols
                unpickled from TASTY.

                @pre coord == NoCoord
            """
            # assert(myCoord == NoCoord)
            # This assertion fails for CommentPickling test.
            # TODO: figure out what's wrong in the setup of CommentPicklingTest and re-enable assertion.
            myCoord := c

        private var myDefTree: Tree | Null := None

        def defTree: Tree =
            """ The tree defining the symbol at pickler time, EmptyTree if none was retained"""
            if (myDefTree == None): tpd.EmptyTree else: myDefTree.nn

        def defTree_=(tree: Tree)(using Context): Unit =
            """ Set defining tree if this symbol retains its definition tree"""
            if (retainsDefTree): myDefTree := tree

        def retainsDefTree(using Context): Boolean =
            """ Does this symbol retain its definition tree?
                A good policy for this needs to balance costs and benefits, where
                costs are mainly memory leaks, in particular across runs.
            """
            ctx.settings.YretainTrees.value or denot.owner.isTerm or #[ no risk of leaking memory after a run for these ]# denot.isOneOf(InlineOrProxy) or #[ need to keep inline info ]# ctx.settings.Whas.safeInit
            or #[ initialization check ]# ctx.settings.YsafeInitGlobal.value

        private var lastDenot: SymDenotation := uninitialized
        """ The last denotation of this symbol"""

        private var checkedPeriod: Period := Nowhere
        private[core] def invalidateDenotCache(): Unit = checkedPeriod := Nowhere

        private[core] def denot_=(d: SymDenotation): Unit =
            """ Set the denotation of this symbol
                `denot` should always be initialized when a new Symbol is created.
            """
            util.Stats.record("Symbol.denot_=")
            lastDenot := d
            checkedPeriod := Nowhere

        def denot(using Context): SymDenotation =
            """ The current denotation of this symbol"""
            util.Stats.record("Symbol.denot")
            if checkedPeriod == ctx.period: lastDenot else: computeDenot(lastDenot)

        private def computeDenot(lastd: SymDenotation)(using Context): SymDenotation =
            # Written that way so that it comes in at 32 bytes and is therefore inlineable for
            # the JIT (reputedly, cutoff is at 35 bytes)
            util.Stats.record("Symbol.computeDenot")
            now = ctx.period
            checkedPeriod := now
            if lastd.validFor.contains(now): lastd else: recomputeDenot(lastd)

        protected def recomputeDenot(lastd: SymDenotation)(using Context): SymDenotation =
            """ Overridden in NoSymbol"""
            util.Stats.record("Symbol.recomputeDenot")
            newd = lastd.current.asInstanceOf[SymDenotation]
            if newd.exists or lastd.initial.validFor.firstPhaseId <= ctx.phaseId: lastDenot := newd
            else:
                # We are trying to bring forward a symbol that is defined only at a later phase
                # (typically, a nested Java class, invisible before erasure).
                # In that case, keep lastDenot as it was and set the checked period to lastDenot's
                # previous validity, which means we will try another bring forward when the symbol
                # is referenced at a later phase. Otherwise we'd get stuck on NoDenotation here.
                # See #15562 and test i15562b in ReplCompilerTests
                checkedPeriod := lastd.validFor
            newd

        def originDenotation: SymDenotation =
            """ The original denotation of this symbol, without forcing anything"""
            lastDenot.initial

        def lastKnownDenotation: SymDenotation =
            """ The last known denotation of this symbol, without going through `current`"""
            lastDenot

        private[dotc] def defRunId: RunId = lastDenot.validFor.runId

        private inline def associatedFileMatches(inline filter: AbstractFile => Boolean)(using Context): Boolean =
            try:
                file = associatedFile
                file != None and filter(file)
            except StaleSymbol as ex:
                # can happen for constructor proxy companions. Test case is pos-macros/i9484.
                False

        def isDefinedInCurrentRun(using Context): Boolean =
            """ Does this symbol come from a currently compiled source file?"""
            span.exists and defRunId == ctx.runId and associatedFileMatches(ctx.run.nn.files.contains)

        def isDefinedInSource(using Context): Boolean =
            """ Is this symbol valid in the current run and has an associated file that is
               not a binary file. e.g. This will return true for
               symbols defined by the user in a prior run of the REPL, that are still valid.
            """
            span.exists and isValidInCurrentRun and associatedFileMatches(not _.ext.isScalaBinary)

        def isDefinedInBinary(using Context): Boolean =
            """ Is this symbol valid in the current run, but comes from the classpath?"""
            isValidInCurrentRun and associatedFileMatches(_.ext.isScalaBinary)

        def isValidInCurrentRun(using Context): Boolean =
            """ Is symbol valid in current run?"""
            (lastDenot.validFor.runId == ctx.runId or stillValid(lastDenot)) and (lastDenot.symbol is self)

        # the last condition is needed because under ctx.staleOK overwritten
        # members keep denotations pointing to the new symbol, so the validity
        # periods check out OK. But once a package member is overridden it is not longer
        # valid. If the option would be removed, the check would be no longer needed.

        def isTerm(using Context): Boolean = lastDenot.isTerm
        def isType(using Context): Boolean = lastDenot.isType

        def asTerm(using Context): TermSymbol =
            assert(isTerm, s"asTerm called on not-a-Term {self}")
            asInstanceOf[TermSymbol]

        def asType(using Context): TypeSymbol =
            assert(isType, s"asType called on not-a-Type {self}")
            asInstanceOf[TypeSymbol]

        def isClass: Boolean = isInstanceOf[ClassSymbol]
        def asClass: ClassSymbol = asInstanceOf[ClassSymbol]

        def isPatternBound(using Context): Boolean =
            """ Is the symbol a pattern bound symbol?"""
            not isClass and self.`is`(Case, butNot = Enum | Module)

        def signature(using Context): Signature =
            """ The symbol's signature if it is completed or a method, NotAMethod otherwise."""
            if lastDenot.isCompleted or lastDenot.`is`(Method): denot.signature else: Signature.NotAMethod

        def isStatic(using Context): Boolean =
            """ Special cased here, because it may be used on naked symbols in substituters"""
            lastDenot.initial.isStatic

        def isMagic(using Context): Boolean = lastDenot.enclosingClass.`is`(Magic)

        def entered(using Context): {self} =
            """ This symbol entered into owner's scope (owner must be a class)."""
            if (self.owner.isClass):
                self.owner.asClass.enter(self)
                if (self.`is`(Module)): self.owner.asClass.enter(self.moduleClass)
            self

        def enteredAfter(phase: DenotTransformer)(using Context): {self} =
            """ Enter this symbol in its class owner after given `phase`. Create a fresh
                denotation for its owner class if the class does not already have one
                that starts being valid after `phase`.
                @pre  Symbol is a class member
            """
            if ctx.phaseId != phase.next.id: atPhase(phase.next)(enteredAfter(phase))
            else:
                match self.owner:
                case (owner: ClassSymbol):
                    if (owner.`is`(Package)):
                        denot.validFor |= InitialPeriod
                        if (self.`is`(Module)): self.moduleClass.validFor |= InitialPeriod
                    else: owner.ensureFreshScopeAfter(phase)
                    assert(
                        self.`is`(Private) or phase.changesMembers,
                        i"{self} entered in {owner} at undeclared phase {phase}"
                    )
                    entered
                case _: self

        def drop()(using Context): Unit =
            """ Remove symbol from scope of owning class"""
            self.owner.asClass.delete(self)
            if (self.`is`(Module)): self.owner.asClass.delete(self.moduleClass)

        def dropAfter(phase: DenotTransformer)(using Context): Unit =
            """ Remove symbol from scope of owning class after given `phase`. Create a fresh
                denotation for its owner class if the class does not already have one that starts being valid after `phase`.
                @pre  Symbol is a class member
            """
            if ctx.phaseId != phase.next.id: atPhase(phase.next)(dropAfter(phase))
            else:
                assert(not self.owner.`is`(Package))
                self.owner.asClass.ensureFreshScopeAfter(phase)
                assert(
                    self.`is`(Private) or phase.changesMembers,
                    i"{self} deleted in {self.owner} at undeclared phase {phase}"
                )
                drop()

        inline def orElse(inline that: Symbol)(using Context): Symbol =
            """ This symbol, if it exists, otherwise the result of evaluating `that`"""
            if (self.exists): self else: that

        def filter(p: Symbol => Boolean): Symbol = if (p(self)): self else: NoSymbol
        """ If this symbol satisfies predicate `p` this symbol, otherwise `NoSymbol`"""

        def name(using Context): ThisName = denot.name.asInstanceOf[ThisName]
        """ The current name of this symbol"""

        def associatedFile(using Context): AbstractFile | Null =
            """ The source or class file from which this class or
                the class containing this symbol was generated, null if not applicable.
                Note that the returned classfile might be from the top-level class
                containing this symbol instead of the directly enclosing class.
            """
            compUnitInfo = compilationUnitInfo
            if compUnitInfo == None: None else: compUnitInfo.associatedFile

        def compilationUnitInfo(using Context): CompilationUnitInfo | Null =
            """ The compilation unit info (associated file, tasty versions, ...).
                Note that the returned CompilationUnitInfo might be from the top-level class
                containing this symbol instead of the directly enclosing class.
                Overridden in ClassSymbol
            """
            lastDenot.topLevelClass.compilationUnitInfo

        def tastyInfo(using Context): Option[TastyInfo] =
            """ The info of the TASTy from which this symbol was loaded, None if not applicable."""
            compUnitInfo = compilationUnitInfo
            if compUnitInfo == None: `None` else: compUnitInfo.tastyInfo

        def binaryFile(using Context): AbstractFile | Null =
            """ The class file from which this class was generated, null if not applicable."""
            file = associatedFile
            if file != None and file.ext.isScalaBinary: file else: None

        def symbol(using ev: DontUseSymbolOnSymbol): Nothing = unsupported("symbol")
        """ A trap to avoid calling x.symbol on something that is already a symbol.
            This would be expanded to `toDenot(x).symbol` which is guaraneteed to be
            the same as `x`.
            With the given setup, all such calls will give implicit-not found errors
        """

        def source(using Context): SourceFile =
            def valid(src: SourceFile): SourceFile =
                if (src.exists and not src.ext.isScalaBinary): src else: NoSource

            if (not denot.exists): NoSource
            else:
                match valid(defTree.source):
                case NoSource:
                    match valid(denot.owner.source):
                    case NoSource:
                        match self:
                        case (cls: ClassSymbol): valid(cls.sourceOfClass)
                        case _ if denot.`is`(Module): valid(denot.moduleClass.source)
                        case _: NoSource
                    case src: src
                case src: src

        @annotation.tailrec def sourceSymbol(using Context): Symbol =  # The module val always has a zero-extent position
            """ A symbol related to `sym` that is defined in source code.

                See `interactive.Interactive.enclosingSourceSymbols`
            """
            if (not denot.exists): self
            else if (denot.`is`(ModuleVal)): self.moduleClass.sourceSymbol
            else if denot.`is`(ExportedType):
                match denot.info.dropAlias.finalResultType.typeConstructor:
                case (tp: NamedType): tp.symbol.sourceSymbol
                case _: self
            else if denot.`is`(ExportedTerm):
                root =
                    match denot.maybeOwner:
                    case (cls: ClassSymbol): cls.rootTreeContaining(name.toString)
                    case _: EmptyTree

                targets =
                    root.collectSubTrees:
                        case (tree: DefDef) if tree.symbol == denot.symbol: methPart(tree.rhs).tpe

                targets.matchWith:
                    case (tp: NamedType) :: _: tp.symbol.sourceSymbol
                    case _: self
            else if denot.`is`(Synthetic):
                linked = denot.linkedClass
                if (linked.exists and not linked.`is`(Synthetic)): linked else: denot.owner.sourceSymbol
            else if (denot.`is`(TypeParam) and denot.maybeOwner.maybeOwner.isAllOf(EnumCase) and denot.maybeOwner.isPrimaryConstructor):
                enclosingEnumCase = denot.maybeOwner.maybeOwner
                caseTypeParam = enclosingEnumCase.typeParams.find(_.name == denot.name)
                if caseTypeParam.exists(_.`is`(Synthetic)):
                    enumClass = enclosingEnumCase.info.firstParent.typeSymbol
                    sourceTypeParam = enumClass.typeParams.find(_.name == denot.name)
                    sourceTypeParam.getOrElse(self)
                else: caseTypeParam.getOrElse(self)
            else if (denot.isPrimaryConstructor): denot.owner.sourceSymbol
            else: self

        def span: Span = if (coord.isSpan): coord.toSpan else: NoSpan
        """ The position of this symbol, or NoSpan if the symbol was not loaded
            from source or from TASTY. This is always a zero-extent position.
        """

        def sourcePos(using Context): SourcePosition =
            src = if source.exists: source else: ctx.source
            WrappedSourceFile.sourcePos(src, span)

        def srcPos: SrcPos = self
        """ This positioned item, widened to `SrcPos`. Used to make clear we only need the
            position, typically for error reporting.
        """

        # ParamInfo types and methods
        def isTypeParam(using Context): Boolean = denot.`is`(TypeParam)
        def paramName(using Context): ThisName = name.asInstanceOf[ThisName]
        def paramInfo(using Context): Type = denot.info
        def paramInfoAsSeenFrom(pre: Type)(using Context): Type = pre.memberInfo(self)
        def paramInfoOrCompleter(using Context): Type = denot.infoOrCompleter
        def paramVariance(using Context): Variance = denot.variance
        def paramRef(using Context): TypeRef = denot.typeRef

        open def copy(using Context)(owner: Symbol = self.owner, name: ThisName = name, flags: FlagSet = self.flags, info: Type = self.info, privateWithin: Symbol = self.privateWithin, coord: Coord = NoCoord, #[ Can be `= owner.coord` once we have new default args ]# compUnitInfo: CompilationUnitInfo | Null = None): Symbol =  # Can be `= owner.compilationUnitInfo` once we have new default args
            """ Copy a symbol, overriding selective fields.
                Note that `coord` and `compilationUnitInfo` will be set from the fields in `owner`, not
                the fields in `sym`.
            """
            coord1 = if (coord == NoCoord): owner.coord else: coord
            compilationUnitInfo1 = if (compUnitInfo == None): owner.compilationUnitInfo else: compUnitInfo
            if isClass:
                newClassSymbol(
                    owner,
                    name.asTypeName,
                    flags,
                    _ => info,
                    privateWithin,
                    coord1,
                    compilationUnitInfo1
                )
            else: newSymbol(owner, name, flags, info, privateWithin, coord1)

        # -------- Printing --------------------------------------------------------

        protected def prefixString: String = "Symbol"
        """ The prefix string to be used when displaying this symbol without denotation"""

        override open def toString: String = lastDenot.toString  # + "#" + id // !!! DEBUG
        open def toText(printer: Printer): Text = printer.toText(self)
        def showLocated(using Context): String = ctx.printer.locatedText(self).show
        def showExtendedLocation(using Context): String = ctx.printer.extendedLocationText(self).show
        def showDcl(using Context): String = ctx.printer.dclText(self).show
        def showKind(using Context): String = ctx.printer.kindString(self)
        def showName(using Context): String = ctx.printer.nameString(self)
        def showFullName(using Context): String = ctx.printer.fullNameString(self)
        override open def hashCode(): Int = id  # for debugging.

    object Symbol:
        """ Forwarders that make the operations of a symbol's denotation available on the symbol.
            They replace an implicit conversion from symbols to denotations.
        """
        extension (sym: Symbol):
            def accessBoundary(base: Symbol)(using Context): Symbol = sym.denot.accessBoundary(base)
            def accessedFieldOrGetter(using Context): Symbol = sym.denot.accessedFieldOrGetter
            def addAnnotation(annot: Annotation)(using Context): Unit = sym.denot.addAnnotation(annot)
            def addAnnotation(cls: ClassSymbol)(using Context): Unit = sym.denot.addAnnotation(cls)

            def addAnnotations(annots: IterableOnce[Annotation])(using Context): Unit =
                sym.denot.addAnnotations(annots)

            def allOverriddenSymbols(using Context): Iterator[Symbol] = sym.denot.allOverriddenSymbols
            def alternatives(using Context): List[SingleDenotation] = sym.denot.alternatives
            def annotations(using Context): List[Annotation] = sym.denot.annotations
            def annotations_=(using Context)(annots: List[Annotation]): Unit = sym.denot.annotations := annots

            def annotationsCarrying(meta: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty, andAlso: Set[Symbol] = Set.empty)(using Context): List[Annotation] =
                sym.denot.annotationsCarrying(meta, orNoneOf, andAlso)

            def annotationsUNSAFE(using Context): List[Annotation] = sym.denot.annotationsUNSAFE
            def appliedRef(using Context): Type = sym.denot.appliedRef
            def asSeenFrom(pre: Type)(using Context): SingleDenotation = sym.denot.asSeenFrom(pre)
            def asSingleDenotation(using Context): SingleDenotation = sym.denot.asSingleDenotation
            def binaryClassName(using Context): String = sym.denot.binaryClassName
            def canMatchInheritedSymbols(using Context): Boolean = sym.denot.canMatchInheritedSymbols
            def children(using Context): List[Symbol] = sym.denot.children
            def companionClass(using Context): Symbol = sym.denot.companionClass
            def companionModule(using Context): Symbol = sym.denot.companionModule
            def completer(using Context): LazyType = sym.denot.completer
            def containsOpaques(using Context): Boolean = sym.denot.containsOpaques

            def copySymDenotation(using Context)(symbol: Symbol = sym, owner: Symbol = sym.denot.owner, name: Name = sym.denot.name, initFlags: FlagSet = UndefinedFlags, info: Type | Null = None, privateWithin: Symbol | Null = None, annotations: List[Annotation] | Null = None, rawParamss: List[List[Symbol]] | Null = None): SymDenotation =
                sym.denot.copySymDenotation(
                    symbol,
                    owner,
                    name,
                    initFlags,
                    info,
                    privateWithin,
                    annotations,
                    rawParamss
                )

            def current(using Context): SingleDenotation = sym.denot.current
            def currentPackageDecls(using Context): MutableScope = sym.denot.currentPackageDecls
            def debugString(using Context): String = sym.denot.debugString
            def definedPeriodsString(using Context): String = sym.denot.definedPeriodsString

            def derivedSingleDenotation(using Context)(symbol: Symbol, info: Type, pre: Type = sym.denot.prefix, isRefinedMethod: Boolean = sym.denot.isRefinedMethod): SingleDenotation =
                sym.denot.derivedSingleDenotation(symbol, info, pre, isRefinedMethod)

            def derivesFrom(base: Symbol)(using Context): Boolean = sym.denot.derivesFrom(base)

            def derivesFrom(base: Symbol, defaultIfUnknown: Boolean)(using Context): Boolean =
                sym.denot.derivesFrom(base, defaultIfUnknown)

            def effectiveName(using Context): Name = sym.denot.effectiveName
            def effectiveOwner(using Context): Symbol = sym.denot.effectiveOwner
            def enclosingClass(using Context): Symbol = sym.denot.enclosingClass
            def enclosingClassNamed(name: Name)(using Context): Symbol = sym.denot.enclosingClassNamed(name)
            def enclosingExtensionMethod(using Context): Symbol = sym.denot.enclosingExtensionMethod
            def enclosingMethod(using Context): Symbol = sym.denot.enclosingMethod
            def enclosingMethodOrStatic(using Context): Symbol = sym.denot.enclosingMethodOrStatic
            def enclosingPackageClass(using Context): Symbol = sym.denot.enclosingPackageClass
            def enclosingSubClass(using Context): Symbol = sym.denot.enclosingSubClass
            def ensureCompleted()(using Context): Unit = sym.denot.ensureCompleted()
            def ensureNotPrivate(using Context): SymDenotation = sym.denot.ensureNotPrivate
            def exists(using Context): Boolean = sym.denot.exists
            def extendedOverriddenSymbols(using Context): Iterator[Symbol] = sym.denot.extendedOverriddenSymbols
            def extensionParam(using Context): Symbol = sym.denot.extensionParam

            def findMember(name: Name, pre: Type, required: FlagSet, excluded: FlagSet)(using Context): Denotation =
                sym.denot.findMember(name, pre, required, excluded)

            def flags(using Context): FlagSet = sym.denot.flags
            def flags_=(using Context)(flags: FlagSet): Unit = sym.denot.flags := flags
            def flagsString(using Context): String = sym.denot.flagsString
            def flagsUNSAFE(using Context): FlagSet = sym.denot.flagsUNSAFE
            def flatName(using Context): Name = sym.denot.flatName
            def fullName(using Context): Name = sym.denot.fullName

            def fullNameSeparated(kind: QualifiedNameKind)(using Context): Name =
                sym.denot.fullNameSeparated(kind)

            def fullNameSeparated(prefixKind: QualifiedNameKind, kind: QualifiedNameKind, name: Name)(using Context): Name =
                sym.denot.fullNameSeparated(prefixKind, kind, name)

            def getAnnotation(cls: Symbol)(using Context): Option[Annotation] = sym.denot.getAnnotation(cls)
            def hasAnnotation(cls: Symbol)(using Context): Boolean = sym.denot.hasAnnotation(cls)
            def hasDefaultParams(using Context): Boolean = sym.denot.hasDefaultParams
            def hasPublicInBinary(using Context): Boolean = sym.denot.hasPublicInBinary
            def hasTargetName(name: Name)(using Context): Boolean = sym.denot.hasTargetName(name)
            def info(using Context): Type = sym.denot.info
            private[dotc] def info_=(using Context)(tp: Type): Unit = sym.denot.info := tp
            def infoOrCompleter(using Context): Type = sym.denot.infoOrCompleter
            def initial(using Context): SymDenotation = sym.denot.initial
            def `is`(flag: Flag)(using Context): Boolean = sym.denot.`is`(flag)
            def `is`(flag: Flag, butNot: FlagSet)(using Context): Boolean = sym.denot.`is`(flag, butNot)
            def isAbsent(canForce: Boolean = True)(using Context): Boolean = sym.denot.isAbsent(canForce)
            def isAbstractOrAliasType(using Context): Boolean = sym.denot.isAbstractOrAliasType
            def isAbstractOrParamType(using Context): Boolean = sym.denot.isAbstractOrParamType

            def isAccessPrivilegedThisType(pre: Type)(using Context): Boolean =
                sym.denot.isAccessPrivilegedThisType(pre)

            def isAccessibleFrom(pre: Type, superAccess: Boolean = False)(using Context): Boolean =
                sym.denot.isAccessibleFrom(pre, superAccess)

            def isAliasType(using Context): Boolean = sym.denot.isAliasType
            def isAllOf(fs: FlagSet)(using Context): Boolean = sym.denot.isAllOf(fs)
            def isAllOf(fs: FlagSet, butNot: FlagSet)(using Context): Boolean = sym.denot.isAllOf(fs, butNot)
            def isAnnotation(using Context): Boolean = sym.denot.isAnnotation
            def isAnonymousClass(using Context): Boolean = sym.denot.isAnonymousClass
            def isAnonymousFunction(using Context): Boolean = sym.denot.isAnonymousFunction
            def isAnonymousModuleVal(using Context): Boolean = sym.denot.isAnonymousModuleVal
            def isAsConcrete(that: Symbol)(using Context): Boolean = sym.denot.isAsConcrete(that)
            def isClassConstructor(using Context): Boolean = sym.denot.isClassConstructor
            def isCoDefinedGiven(cls: Symbol)(using Context): Boolean = sym.denot.isCoDefinedGiven(cls)
            def isCoDefinedWith(other: Symbol)(using Context): Boolean = sym.denot.isCoDefinedWith(other)
            def isCompleted(using Context): Boolean = sym.denot.isCompleted
            def isCompleting(using Context): Boolean = sym.denot.isCompleting
            def isConstructor(using Context): Boolean = sym.denot.isConstructor
            def isContainedIn(boundary: Symbol)(using Context): Boolean = sym.denot.isContainedIn(boundary)
            def isEffectiveRoot(using Context): Boolean = sym.denot.isEffectiveRoot
            def isEffectivelyErased(using Context): Boolean = sym.denot.isEffectivelyErased
            def isEffectivelyFinal(using Context): Boolean = sym.denot.isEffectivelyFinal
            def isEffectivelySealed(using Context): Boolean = sym.denot.isEffectivelySealed
            def isEmptyPackage(using Context): Boolean = sym.denot.isEmptyPackage
            def isErased(using Context): Boolean = sym.denot.isErased
            def isError(using Context): Boolean = sym.denot.isError
            def isExtensibleClass(using Context): Boolean = sym.denot.isExtensibleClass
            def isGetter(using Context): Boolean = sym.denot.isGetter
            def isImport(using Context): Boolean = sym.denot.isImport
            def isIncompleteIn(base: Symbol)(using Context): Boolean = sym.denot.isIncompleteIn(base)
            def isInlineMethod(using Context): Boolean = sym.denot.isInlineMethod
            def isInlineTrait(using Context): Boolean = sym.denot.isInlineTrait

            def isJavaStaticAccessedInTrait(cls: Symbol)(using Context): Boolean =
                sym.denot.isJavaStaticAccessedInTrait(cls)

            def isJavaStaticsClass(using Context): Boolean = sym.denot.isJavaStaticsClass
            def isLinkedWith(other: Symbol)(using Context): Boolean = sym.denot.isLinkedWith(other)
            def isLocalDummy(using Context): Boolean = sym.denot.isLocalDummy
            def isLocalToCompilationUnit(using Context): Boolean = sym.denot.isLocalToCompilationUnit
            def isMutableVar(using Context): Boolean = sym.denot.isMutableVar
            def isMutableVarOrAccessor(using Context): Boolean = sym.denot.isMutableVarOrAccessor
            def isNoInitsRealClass(using Context): Boolean = sym.denot.isNoInitsRealClass
            def isNotRuntimeClass(using Context): Boolean = sym.denot.isNotRuntimeClass
            def isNullableClass(using Context): Boolean = sym.denot.isNullableClass
            def isNullableClassAfterErasure(using Context): Boolean = sym.denot.isNullableClassAfterErasure
            def isNumericValueClass(using Context): Boolean = sym.denot.isNumericValueClass
            def isOneOf(fs: FlagSet)(using Context): Boolean = sym.denot.isOneOf(fs)
            def isOneOf(fs: FlagSet, butNot: FlagSet)(using Context): Boolean = sym.denot.isOneOf(fs, butNot)
            def isOpaqueAlias(using Context): Boolean = sym.denot.isOpaqueAlias
            def isPackageObject(using Context): Boolean = sym.denot.isPackageObject
            def isPrimaryConstructor(using Context): Boolean = sym.denot.isPrimaryConstructor
            def isPrimitiveValueClass(using Context): Boolean = sym.denot.isPrimitiveValueClass

            def isProperlyContainedIn(boundary: Symbol)(using Context): Boolean =
                sym.denot.isProperlyContainedIn(boundary)

            def isProvisional(using Context): Boolean = sym.denot.isProvisional
            def isPublic(using Context): Boolean = sym.denot.isPublic

            def isRawSpecializedTraitImplementationClass(using Context): Boolean =
                sym.denot.isRawSpecializedTraitImplementationClass

            def isRealClass(using Context): Boolean = sym.denot.isRealClass
            def isRealMethod(using Context): Boolean = sym.denot.isRealMethod
            def isRefinementClass(using Context): Boolean = sym.denot.isRefinementClass
            def isRetainedInlineMethod(using Context): Boolean = sym.denot.isRetainedInlineMethod
            def isRoot(using Context): Boolean = sym.denot.isRoot
            def isScala2Macro(using Context): Boolean = sym.denot.isScala2Macro
            def isScala2MacroInScala3(using Context): Boolean = sym.denot.isScala2MacroInScala3
            def isSecondaryConstructor(using Context): Boolean = sym.denot.isSecondaryConstructor
            def isSelfSym(using Context): Boolean = sym.denot.isSelfSym
            def isSerializable(using Context): Boolean = sym.denot.isSerializable
            def isSetter(using Context): Boolean = sym.denot.isSetter
            def isSignaturePolymorphic(using Context): Boolean = sym.denot.isSignaturePolymorphic
            def isSkolem(using Context): Boolean = sym.denot.isSkolem
            def isSpecializedMethod(using Context): Boolean = sym.denot.isSpecializedMethod
            def isSpecializedTrait(using Context): Boolean = sym.denot.isSpecializedTrait

            def isSpecializedTraitImplementationClass(using Context): Boolean =
                sym.denot.isSpecializedTraitImplementationClass

            def isSpecializedTraitInterface(using Context): Boolean = sym.denot.isSpecializedTraitInterface
            def isStableMember(using Context): Boolean = sym.denot.isStableMember
            def isStaticConstructor(using Context): Boolean = sym.denot.isStaticConstructor
            def isStaticOwner(using Context): Boolean = sym.denot.isStaticOwner
            def isSubClass(base: Symbol)(using Context): Boolean = sym.denot.isSubClass(base)
            def isTopLevelClass(using Context): Boolean = sym.denot.isTopLevelClass
            def isTopLevelDefinitionsObject(using Context): Boolean = sym.denot.isTopLevelDefinitionsObject
            def isTransparentClass(using Context): Boolean = sym.denot.isTransparentClass
            def isValueClass(using Context): Boolean = sym.denot.isValueClass
            def isValueClassConvertMethod(using Context): Boolean = sym.denot.isValueClassConvertMethod
            def isWeakOwner(using Context): Boolean = sym.denot.isWeakOwner
            def isWrappedToplevelDef(using Context): Boolean = sym.denot.isWrappedToplevelDef
            def javaBinaryName(using Context): String = sym.denot.javaBinaryName
            def javaClassName(using Context): String = sym.denot.javaClassName
            def javaSimpleName(using Context): String = sym.denot.javaSimpleName
            def javaTypeRef(using Context): TypeRef = sym.denot.javaTypeRef

            def keepAnnotationsCarrying(phase: DenotTransformer, meta: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty, andAlso: Set[Symbol] = Set.empty)(using Context): Unit =
                sym.denot.keepAnnotationsCarrying(phase, meta, orNoneOf, andAlso)

            def kindString(using Context): String = sym.denot.kindString
            def lexicallyEnclosingClass(using Context): Symbol = sym.denot.lexicallyEnclosingClass
            def linkedClass(using Context): Symbol = sym.denot.linkedClass
            def mapInfo(f: Type => Type)(using Context): SingleDenotation = sym.denot.mapInfo(f)
            def markAbsent()(using Context): Unit = sym.denot.markAbsent()
            def matchNullaryLoosely(using Context): Boolean = sym.denot.matchNullaryLoosely
            def matches(other: SingleDenotation)(using Context): Boolean = sym.denot.matches(other)

            def matchingDecl(using Context)(inClass: Symbol, site: Type, name: Name = sym.denot.name): Symbol =
                sym.denot.matchingDecl(inClass, site, name)

            def matchingMember(site: Type)(using Context): Symbol = sym.denot.matchingMember(site)
            def mayDeriveFrom(base: Symbol)(using Context): Boolean = sym.denot.mayDeriveFrom(base)
            def maybeOwner(using Context): Symbol = sym.denot.maybeOwner

            def memberCanMatchInheritedSymbols(using Context): Boolean =
                sym.denot.memberCanMatchInheritedSymbols

            def membersNeedAsSeenFrom(pre: Type)(using Context): Boolean = sym.denot.membersNeedAsSeenFrom(pre)
            def moduleClass(using Context): Symbol = sym.denot.moduleClass
            def namedType(using Context): NamedType = sym.denot.namedType
            def nextOverriddenSymbol(using Context): Symbol = sym.denot.nextOverriddenSymbol
            def opaqueAlias(using Context): Type = sym.denot.opaqueAlias

            def opaqueToBounds(info: Type, rhs: tpd.Tree, tparams: List[TypeSymbol])(using Context): Type =
                sym.denot.opaqueToBounds(info, rhs, tparams)

            def originalName(using Context): Name = sym.denot.originalName
            def originalOwner(using Context): Symbol = sym.denot.originalOwner
            def originalSignaturePolymorphic(using Context): Denotation = sym.denot.originalSignaturePolymorphic

            def overriddenSymbol(using Context)(inClass: ClassSymbol, siteClass: ClassSymbol = sym.denot.owner.asClass): Symbol =
                sym.denot.overriddenSymbol(inClass, siteClass)

            def overridingSymbol(inClass: ClassSymbol)(using Context): Symbol =
                sym.denot.overridingSymbol(inClass)

            def owner(using Context): Symbol = sym.denot.owner
            def ownersIterator(using Context): Iterator[Symbol] = sym.denot.ownersIterator
            def paramSymss(using Context): List[List[Symbol]] = sym.denot.paramSymss
            def primaryConstructor(using Context): Symbol = sym.denot.primaryConstructor
            def privateWithin(using Context): Symbol = sym.denot.privateWithin
            def protectedOwner(using Context): Symbol = sym.denot.protectedOwner
            def rawParamss(using Context): List[List[Symbol]] = sym.denot.rawParamss
            def rawParamss_=(using Context)(pss: List[List[Symbol]]): Unit = sym.denot.rawParamss := pss
            def reachablePrefix(using Context): Type = sym.denot.reachablePrefix
            def reachableRawTypeRef(using Context): Type = sym.denot.reachableRawTypeRef
            def reachableTermRef(using Context): Type = sym.denot.reachableTermRef
            def reachableThisType(using Context): Type = sym.denot.reachableThisType
            def registerCompanion(target: Symbol)(using Context): Unit = sym.denot.registerCompanion(target)
            def registeredCompanion(using Context): Symbol = sym.denot.registeredCompanion
            def registeredCompanion_=(using Context)(c: Symbol): Unit = sym.denot.registeredCompanion := c
            def removeAnnotation(cls: Symbol)(using Context): Unit = sym.denot.removeAnnotation(cls)
            def requiredClass(pname: PreName)(using Context): ClassSymbol = sym.denot.requiredClass(pname)
            def requiredMethod(pname: PreName)(using Context): TermSymbol = sym.denot.requiredMethod(pname)

            def requiredMethod(pname: PreName, argTypes: List[Type])(using Context): TermSymbol =
                sym.denot.requiredMethod(pname, argTypes)

            def requiredMethodRef(name: PreName)(using Context): TermRef = sym.denot.requiredMethodRef(name)

            def requiredMethodRef(name: PreName, argTypes: List[Type])(using Context): TermRef =
                sym.denot.requiredMethodRef(name, argTypes)

            def requiredType(pname: PreName)(using Context): TypeSymbol = sym.denot.requiredType(pname)
            def requiredValue(pname: PreName)(using Context): TermSymbol = sym.denot.requiredValue(pname)
            def requiredValueRef(name: PreName)(using Context): TermRef = sym.denot.requiredValueRef(name)
            def resetFlag(flags: FlagSet)(using Context): Unit = sym.denot.resetFlag(flags)
            def scalacLinkedClass(using Context): Symbol = sym.denot.scalacLinkedClass
            def sealedDescendants(using Context): List[Symbol] = sym.denot.sealedDescendants
            def seesOpaques(using Context): Boolean = sym.denot.seesOpaques
            def setFlag(flags: FlagSet)(using Context): Unit = sym.denot.setFlag(flags)

            def setFlagFrom(phase: DenotTransformer, flags: FlagSet)(using Context): Unit =
                sym.denot.setFlagFrom(phase, flags)

            def setNoInitsFlags(parentFlags: FlagSet, bodyFlags: FlagSet)(using Context): Unit =
                sym.denot.setNoInitsFlags(parentFlags, bodyFlags)

            def setParamss(paramss: List[List[Symbol]])(using Context): Unit = sym.denot.setParamss(paramss)

            def setParamssFromDefs(paramss: List[tpd.ParamClause])(using Context): Unit =
                sym.denot.setParamssFromDefs(paramss)

            def setPrivateWithin(pw: Symbol)(using Context): Unit = sym.denot.setPrivateWithin(pw)
            def setStableConstructor()(using Context): Unit = sym.denot.setStableConstructor()
            def setTargetName(name: Name)(using Context): Unit = sym.denot.setTargetName(name)
            def skipLocalDummy(using Context): Symbol = sym.denot.skipLocalDummy
            def skipLocalOwners(using Context): Symbol = sym.denot.skipLocalOwners
            def skipStrictValDef(using Context): Symbol = sym.denot.skipStrictValDef
            def skipWeakOwner(using Context): Symbol = sym.denot.skipWeakOwner
            def sourceModule(using Context): Symbol = sym.denot.sourceModule
            def suchThat(p: Symbol => Boolean)(using Context): SingleDenotation = sym.denot.suchThat(p)
            def targetName(using Context): Name = sym.denot.targetName
            def termRef(using Context): TermRef = sym.denot.termRef
            def thisType(using Context): Type = sym.denot.thisType
            def topLevelClass(using Context): Symbol = sym.denot.topLevelClass

            def transformAnnotations(f: Annotation => Annotation)(using Context): Unit =
                sym.denot.transformAnnotations(f)

            def typeParamCreationFlags(using Context): FlagSet = sym.denot.typeParamCreationFlags
            def typeParams(using Context): List[TypeSymbol] = sym.denot.typeParams
            def typeRef(using Context): TypeRef = sym.denot.typeRef
            def underlyingSymbol(using Context): Symbol = sym.denot.underlyingSymbol

            def unforcedAnnotation(cls: Symbol)(using Context): Option[Annotation] =
                sym.denot.unforcedAnnotation(cls)

            def unforcedDecls(using Context): Scope = sym.denot.unforcedDecls
            def unforcedInfo(using Context): Option[Type] = sym.denot.unforcedInfo
            def updateAnnotation(annot: Annotation)(using Context): Unit = sym.denot.updateAnnotation(annot)

            def updateAnnotationsAfter(phase: DenotTransformer, annots: List[Annotation])(using Context): Unit =
                sym.denot.updateAnnotationsAfter(phase, annots)

            def validFor(using Context): Period = sym.denot.validFor
            def validFor_=(using Context)(p: Period): Unit = sym.denot.validFor := p
            def variance(using Context): Variance = sym.denot.variance
    end Symbol

    type TermSymbol = {_: Symbol with type ThisName = TermName}
    type TypeSymbol = {_: Symbol with type ThisName = TypeName}

    class ClassSymbol #[private[Symbols]]# (coord: Coord, val compUnitInfo: CompilationUnitInfo | Null, id: Int, nestingLevel: Int) extends Symbol(coord, id, nestingLevel):
        type ThisName = TypeName
        type TreeOrProvider = tpd.TreeProvider | tpd.Tree
        private var myTree: TreeOrProvider := tpd.EmptyTree

        def rootTree(using Context): Tree = rootTreeContaining("")
        """ If this is a top-level class and `-Yretain-trees` (or `-from-tasty`) is set.
           Returns the TypeDef tree (possibly wrapped inside PackageDefs) for this class, otherwise EmptyTree.
           This will force the info of the class.
        """

        def rootTreeContaining(id: String)(using Context): Tree =
            """ Same as `tree` but load tree only if `id == ""` or the tree might contain `id`.
                For Tasty trees this means consulting whether the name table defines `id`.
                For already loaded trees, we maintain the referenced ids in an attachment.
            """
            match denot.infoOrCompleter:
            case (_: NoCompleter): ()
            case _: denot.ensureCompleted()
            match myTree:
            case (fn: TreeProvider):
                if (id.isEmpty or fn.mightContain(id)):
                    tree = fn.tree
                    myTree := tree
                    tree
                else: tpd.EmptyTree
            case (tree: Tree @unchecked): if (id.isEmpty or mightContain(tree, id)): tree else: tpd.EmptyTree

        def rootTreeOrProvider: TreeOrProvider = myTree
        private[dotc] def rootTreeOrProvider_=(t: TreeOrProvider)(using Context): Unit = myTree := t

        private def mightContain(tree: Tree, id: String)(using Context): Boolean =
            ids =
                match tree.getAttachment(Ids):
                case Some(ids): ids
                case `None`:
                    idSet = mutable.SortedSet[String]()
                    tree.foreachSubTree:
                        case (tree: tpd.NameTree) if tree.name.toTermName.isInstanceOf[SimpleName]:
                            idSet += tree.name.toString
                        case _: ()
                    ids = idSet.toArray
                    tree.putAttachment(Ids, ids)
                    ids

            ids.binarySearch(id) >= 0

        override def compilationUnitInfo(using Context): CompilationUnitInfo | Null =
            """ The source or class file from which this class was generated, null if not applicable."""
            if compUnitInfo != None or self.`is`(Package) or self.owner.`is`(Package): compUnitInfo
            else: super.compilationUnitInfo

        private var mySource: SourceFile := NoSource

        def sourceOfClass(using Context): SourceFile =
            atPhaseNoLater(flattenPhase):
                if not mySource.exists and not denot.`is`(Package):
                    # this allows sources to be added in annotations after `sourceOfClass` is first called
                    file = associatedFile
                    if file != None and not file.ext.isScalaBinary: mySource := ctx.getSource(file)
                    else if not mySource.exists:
                        compUnitInfo = compilationUnitInfo
                        if compUnitInfo != None:
                            match compUnitInfo.tastyInfo.flatMap(_.attributes.sourceFile):
                            case Some(path): mySource := ctx.getSource(path)
                            case _: ()
                        if not mySource.exists:
                            mySource :=
                                match denot.topLevelClass.unforcedAnnotation(defn.SourceFileAnnot):
                                case Some(sourceAnnot):
                                    match sourceAnnot.argumentConstant(0):
                                    case Some(Constant(path: String)): ctx.getSource(path)
                                    case _: NoSource
                                case _: NoSource
                mySource

        def classDenot(using Context): ClassDenotation = denot.asInstanceOf[ClassDenotation]
        override protected def prefixString: String = "ClassSymbol"

    object ClassSymbol:
        """ Forwarders that make the operations of a class symbol's class denotation available
            on the symbol. They replace an implicit conversion from class symbols to class denotations.
        """
        extension (cls: ClassSymbol):
            def baseClasses(using onBehalf: BaseData, ctx: Context): List[ClassSymbol] =
                cls.classDenot.baseClasses

            def baseClassesLength(using onBehalf: BaseData, ctx: Context): Int =
                cls.classDenot.baseClassesLength

            def baseTypeOf(tp: Type)(using Context): Type = cls.classDenot.baseTypeOf(tp)
            def classInfo(using Context): ClassInfo = cls.classDenot.classInfo
            def delete(sym: Symbol)(using Context): Unit = cls.classDenot.delete(sym)

            def ensureFreshScopeAfter(phase: DenotTransformer)(using Context): Unit =
                cls.classDenot.ensureFreshScopeAfter(phase)

            def enter(sym: Symbol, scope: Scope = EmptyScope)(using Context): Unit =
                cls.classDenot.enter(sym, scope)

            def findMemberNoShadowingBasedOnFlags(name: Name, pre: Type, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): Denotation =
                cls.classDenot.findMemberNoShadowingBasedOnFlags(name, pre, required, excluded)

            def givenSelfType(using Context): Type = cls.classDenot.givenSelfType
            def invalidateBaseTypeCache()(using Context): Unit = cls.classDenot.invalidateBaseTypeCache()
            def invalidateMemberCaches()(using Context): Unit = cls.classDenot.invalidateMemberCaches()

            def mayHaveCommonChild(that: ClassSymbol)(using Context): Boolean =
                cls.classDenot.mayHaveCommonChild(that)

            def memberNames(keepOnly: NameFilter)(using onBehalf: MemberNames, ctx: Context): Set[Name] =
                cls.classDenot.memberNames(keepOnly)

            def membersNamed(name: Name)(using Context): PreDenotation = cls.classDenot.membersNamed(name)

            def nonPrivateMembersNamed(name: Name)(using Context): PreDenotation =
                cls.classDenot.nonPrivateMembersNamed(name)

            def paramAccessors(using Context): List[Symbol] = cls.classDenot.paramAccessors
            def paramGetters(using Context): List[Symbol] = cls.classDenot.paramGetters
            def parentSyms(using Context): List[Symbol] = cls.classDenot.parentSyms
            def parentTypes(using Context): List[Type] = cls.classDenot.parentTypes

            def replace(prev: Symbol, replacement: Symbol)(using Context): Unit =
                cls.classDenot.replace(prev, replacement)

            def superClass(using Context): Symbol = cls.classDenot.superClass
            def unforcedRegisteredCompanion(using Context): Symbol = cls.classDenot.unforcedRegisteredCompanion
    end ClassSymbol

    @sharable object NoSymbol extends Symbol(NoCoord, 0, 0):
        override def compilationUnitInfo(using Context): CompilationUnitInfo | Null =
            CompilationUnitInfo(NoSource.file)

        override def recomputeDenot(lastd: SymDenotation)(using Context): SymDenotation = NoDenotation

    NoDenotation  # force it in order to set `denot` field of NoSymbol

    witness object toDenot extends ImplicitConversion:
        """ Makes all denotation operations available on symbols"""
        def apply(sym: Symbol)(using Context): SymDenotation = sym.denot

    witness object toClassDenot extends ImplicitConversion:
        """ Makes all class denotation operations available on class symbols"""
        def apply(cls: ClassSymbol)(using Context): ClassDenotation = cls.classDenot

    def defn(using Context): Definitions = ctx.definitions
    """ The Definitions object"""

    def currentClass(using Context): ClassSymbol = ctx.owner.enclosingClass.asClass
    """ The current class"""

    type MutableSymbolMap[T] = EqHashMap[Symbol, T]
    def MutableSymbolMap[T](): EqHashMap[Symbol, T] = EqHashMap[Symbol, T]()

    def MutableSymbolMap[T](initialCapacity: Int): EqHashMap[Symbol, T] =
        EqHashMap[Symbol, T](initialCapacity)

    # ---- Symbol creation methods ----------------------------------

    def newSymbol[N <: Name](using Context)(owner: Symbol, name: N, flags: FlagSet, info: Type, privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, nestingLevel: Int = ctx.nestingLevel): {_: Symbol with type ThisName = N} =
        """ Create a symbol from its fields (info may be lazy)"""
        sym =
            new Symbol(coord, ctx.base.nextSymId, nestingLevel).asInstanceOf[{_: Symbol with type ThisName = N}]

        denot = SymDenotation(sym, owner, name, flags, info, privateWithin)
        sym.denot := denot
        sym

    def newClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, infoFn: ClassSymbol => Type, privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): ClassSymbol =
        """ Create a class symbol from its non-info fields and a function
            producing its info (the produced info may be lazy).
        """
        cls = new ClassSymbol(coord, compUnitInfo, ctx.base.nextSymId, ctx.nestingLevel)
        denot = SymDenotation(cls, owner, name, flags, infoFn(cls), privateWithin)
        cls.denot := denot
        cls

    def newCompleteClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, parents: List[TypeRef], decls: Scope, selfInfo: Type = NoType, privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): ClassSymbol =
        """ Create a class symbol from its non-info fields and the fields of its info."""
        newClassSymbol(
            owner,
            name,
            flags,
            ClassInfo(owner.thisType, _, parents, decls, selfInfo),
            privateWithin,
            coord,
            compUnitInfo
        )

    def newNormalizedClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, parentTypes: List[Type], selfInfo: Type = NoType, privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): ClassSymbol =
        """ Same as `newCompleteClassSymbol` except that `parents` can be a list of arbitrary
            types which get normalized into type refs and parameter bindings.
        """
        def completer =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    cls = denot.asClass.classSymbol
                    decls = newScope
                    denot.info := ClassInfo(owner.thisType, cls, parentTypes.map(_.dealias), decls, selfInfo)

        newClassSymbol(owner, name, flags, completer, privateWithin, coord, compUnitInfo)

    def newNormalizedClassSymbol(owner: Symbol, name: TypeName, flags: FlagSet, parentTypes: Symbol => List[Type], selfInfo: Type, privateWithin: Symbol, annotations: List[Tree], coord: Coord, compUnitInfo: CompilationUnitInfo | Null)(using Context): ClassSymbol =
        """ Same as the other `newNormalizedClassSymbol` except that `parents` can be a function returning a list of arbitrary
            types which get normalized into type refs and parameter bindings and annotations can be assigned in the completer.
        """
        def completer =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    cls = denot.asClass.classSymbol
                    decls = newScope
                    parents = parentTypes(cls).map(_.dealias)
                    assert(
                        parents.nonEmpty and not parents.head.typeSymbol.`is`(dotc.core.Flags.Trait),
                        "First parent must be a class"
                    )
                    denot.info := ClassInfo(owner.thisType, cls, parents, decls, selfInfo)
                    denot.annotations := annotations.map(Annotations.Annotation(_))

        newClassSymbol(owner, name, flags, completer, privateWithin, coord, compUnitInfo)

    def newRefinedClassSymbol(coord: Coord = NoCoord)(using Context): ClassSymbol =
        newCompleteClassSymbol(
            ctx.owner,
            tpnme.REFINE_CLASS,
            NonMember,
            parents = Nil,
            newScope,
            coord = coord
        )

    def newModuleSymbol(owner: Symbol, name: TermName, modFlags: FlagSet, clsFlags: FlagSet, infoFn: (TermSymbol, ClassSymbol) => Type, #[ typically a ModuleClassCompleterWithDecls ]# privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): TermSymbol =
        """ Create a module symbol with associated module class
            from its non-info fields and a function producing the info
            of the module class (this info may be lazy).
        """
        base = owner.thisType
        modclsFlags = clsFlags | ModuleClassCreationFlags
        modclsName = name.toTypeName.adjustIfModuleClass(modclsFlags)

        module =
            newSymbol(owner, name, modFlags | ModuleValCreationFlags, NoCompleter, privateWithin, coord)

        modcls =
            newClassSymbol(
                owner,
                modclsName,
                modclsFlags,
                infoFn(module, _),
                privateWithin,
                coord,
                compUnitInfo
            )

        module.info :=
            if (modcls.isCompleted): TypeRef(owner.thisType, modcls) else: new ModuleCompleter(modcls)
        module

    def newCompleteModuleSymbol(owner: Symbol, name: TermName, modFlags: FlagSet, clsFlags: FlagSet, parents: List[TypeRef], decls: Scope, privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): TermSymbol =
        """ Create a module symbol with associated module class
            from its non-info fields and the fields of the module class info.
            @param flags  The combined flags of the module and the module class
                          These are masked with RetainedModuleValFlags/RetainedModuleClassFlags.
        """
        newModuleSymbol(
            owner,
            name,
            modFlags,
            clsFlags,
            (module, modcls) => ClassInfo(owner.thisType, modcls, parents, decls, TermRef(owner.thisType, module)),
            privateWithin,
            coord,
            compUnitInfo
        )

    def newNormalizedModuleSymbol(owner: Symbol, name: TermName, modFlags: FlagSet, clsFlags: FlagSet, parentTypes: List[Type], decls: Scope, privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): TermSymbol =
        """ Same as `newCompleteModuleSymbol` except that `parents` can be a list of arbitrary
            types which get normalized into type refs and parameter bindings.
        """
        def completer(module: Symbol) =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    cls = denot.asClass.classSymbol
                    decls = newScope
                    denot.info :=
                        ClassInfo(owner.thisType, cls, parentTypes.map(_.dealias), decls, TermRef(owner.thisType, module))

        newModuleSymbol(
            owner,
            name,
            modFlags,
            clsFlags,
            (module, modcls) => completer(module),
            privateWithin,
            coord,
            compUnitInfo
        )

    def newNormalizedModuleSymbol(owner: Symbol, name: TermName, modFlags: FlagSet, clsFlags: FlagSet, parentTypes: ClassSymbol => List[Type], decls: Scope, privateWithin: Symbol, coord: Coord, compUnitInfo: CompilationUnitInfo | Null)(using Context): TermSymbol =
        """ Same as `newNormalizedModuleSymbol` except that `parents` can be a function returning a list of arbitrary
            types which get normalized into type refs and parameter bindings.
        """
        def completer(module: Symbol) =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    cls = denot.asClass.classSymbol
                    decls = newScope
                    parents = parentTypes(cls).map(_.dealias)
                    assert(
                        parents.nonEmpty and not parents.head.typeSymbol.`is`(dotc.core.Flags.Trait),
                        "First parent must be a class"
                    )
                    denot.info := ClassInfo(owner.thisType, cls, parents, decls, TermRef(owner.thisType, module))

        newModuleSymbol(
            owner,
            name,
            modFlags,
            clsFlags,
            (module, modcls) => completer(module),
            privateWithin,
            coord,
            compUnitInfo
        )

    def newPackageSymbol(owner: Symbol, name: TermName, infoFn: (TermSymbol, ClassSymbol) => LazyType)(using Context): TermSymbol =
        """ Create a package symbol with associated package class
            from its non-info fields and a lazy type for loading the package's members.
        """
        newModuleSymbol(owner, name, PackageCreationFlags, PackageCreationFlags, infoFn)

    def newCompletePackageSymbol(owner: Symbol, name: TermName, modFlags: FlagSet = EmptyFlags, clsFlags: FlagSet = EmptyFlags, decls: Scope = newScope(0))(using Context): TermSymbol =
        """ Create a package symbol with associated package class
            from its non-info fields its member scope.
        """
        newCompleteModuleSymbol(
            owner,
            name,
            modFlags | PackageCreationFlags,
            clsFlags | PackageCreationFlags,
            Nil,
            decls
        )

    def newPatternBoundSymbol(name: Name, info: Type, span: Span, addToGadt: Boolean = True, flags: FlagSet = EmptyFlags)(using Context): Symbol =
        """ Define a new symbol associated with a Bind or pattern wildcard and, by default, make it gadt narrowable."""
        sym = newSymbol(ctx.owner, name, Case | flags, info, coord = span)
        if (addToGadt and name.isTypeName): ctx.gadtState.addToConstraint(sym)
        sym

    def newStubSymbol(owner: Symbol, name: Name, compUnitInfo: CompilationUnitInfo | Null = None)(using Context): Symbol =
        """ Create a stub symbol that will issue a missing reference error
            when attempted to be completed.
        """
        def stubCompleter = new StubInfo
        normalizedOwner = if (owner.`is`(ModuleVal)): owner.moduleClass else: owner
        typr.println:
            s"creating stub for {name.show}, owner = {normalizedOwner.denot.debugString}, compilation unit = {compUnitInfo}"
        typr.println(s"decls = {normalizedOwner.unforcedDecls.toList.map(_.debugString).mkString("\n  ")}")  # !!! DEBUG

        #if (base.settings.debug.value) throw new Error()
        stub =
            match name:
            case (name: TermName):
                newModuleSymbol(
                    normalizedOwner,
                    name,
                    EmptyFlags,
                    EmptyFlags,
                    stubCompleter,
                    compUnitInfo = compUnitInfo
                )
            case (name: TypeName):
                newClassSymbol(normalizedOwner, name, EmptyFlags, stubCompleter, compUnitInfo = compUnitInfo)

        stub

    def newLocalDummy(cls: Symbol, coord: Coord = NoCoord)(using Context): TermSymbol =
        """ Create the local template dummy of given class `cls`.
            In a template

               trait T { val fld: Int; { val x: int = 2 }; val fld2 = { val y = 2; y }}

            the owner of `x` is the local dummy of the template. The owner of the local
            dummy is then the class of the template itself. By contrast, the owner of `y`
            would be `fld2`. There is a single local dummy per template.
        """
        newSymbol(cls, nme.localDummyName(cls), NonMember, NoType)

    def newImportSymbol(owner: Symbol, expr: Tree, coord: Coord = NoCoord)(using Context): TermSymbol =
        """ Create an import symbol pointing back to given qualifier `expr`."""
        newImportSymbol(owner, ImportType(expr), coord = coord)

    def newImportSymbol(owner: Symbol, info: Type, coord: Coord)(using Context): TermSymbol =
        """ Create an import symbol with given `info`."""
        newSymbol(owner, nme.IMPORT, Synthetic | NonMember, info, coord = coord)

    def newConstructor(cls: ClassSymbol, flags: FlagSet, paramNames: List[TermName], paramTypes: List[Type], privateWithin: Symbol = NoSymbol, coord: Coord = NoCoord)(using Context): TermSymbol =
        """ Create a class constructor symbol for given class `cls`."""
        newSymbol(
            cls,
            nme.CONSTRUCTOR,
            flags | Method,
            MethodType(paramNames, paramTypes, cls.typeRef),
            privateWithin,
            coord
        )

    def newAnonFun(owner: Symbol, info: Type, coord: Coord = NoCoord)(using Context): TermSymbol =
        """ Create an anonymous function symbol"""
        newSymbol(owner, nme.ANON_FUN, Synthetic | Method, info, coord = coord)

    def newDefaultConstructor(cls: ClassSymbol)(using Context): TermSymbol =
        """ Create an empty default constructor symbol for given class `cls`."""
        newConstructor(cls, EmptyFlags, Nil, Nil)

    def newLazyImplicit(info: Type, coord: Coord = NoCoord)(using Context): TermSymbol =
        newSymbol(ctx.owner, LazyImplicitName.fresh(), EmptyFlags, info, coord = coord)

    def newSelfSym(cls: ClassSymbol, name: TermName = nme.WILDCARD, selfInfo: Type = NoType)(using Context): TermSymbol =
        """ Create a symbol representing a selftype declaration for class `cls`."""
        newSymbol(cls, name, SelfSymFlags, selfInfo.orElse(cls.classInfo.selfType), coord = cls.coord)

    def newTypeParams(owner: Symbol, names: List[TypeName], flags: FlagSet, boundsFn: List[TypeRef] => List[Type])(using Context): List[TypeSymbol] =
        """ Create new type parameters with given owner, names, and flags.
            @param boundsFn  A function that, given type refs to the newly created
                             parameters returns a list of their bounds.
        """
        tparamBuf = new mutable.ListBuffer[TypeSymbol]
        trefBuf = new mutable.ListBuffer[TypeRef]
        for name in names:
            tparam = newSymbol(owner, name, flags | owner.typeParamCreationFlags, NoType, coord = owner.coord)
            tparamBuf += tparam
            trefBuf += TypeRef(owner.thisType, tparam)
        tparams = tparamBuf.toList
        bounds = boundsFn(trefBuf.toList)
        for (tparam, bound) in tparams.lazyZip(bounds): tparam.info := bound
        tparams

    def newSkolem(owner: Symbol, tp: Type)(using Context): TermSymbol =
        """ Create a new skolem symbol. This is not the same as SkolemType, even though the
            motivation (create a singleton referencing to a type) is similar.
        """
        newSymbol(owner, nme.SKOLEM, SyntheticArtifact | NonMember | Permanent, tp)

    def newErrorSymbol(owner: Symbol, name: Name, msg: Message)(using Context): Symbol =
        errType = ErrorType(msg)
        newSymbol(owner, name, SyntheticArtifact, if (name.isTypeName): TypeAlias(errType) else: errType)

    def mapSymbols(originals: List[Symbol], ttmap: TreeTypeMap, mapAlways: Boolean = False)(using Context): List[Symbol] =
        """ Map given symbols, subjecting their attributes to the mappings
            defined in the given TreeTypeMap `ttmap`.
            Cross symbol references are brought over from originals to copies.
            Do not copy any symbols if all attributes of all symbols stay the same
            and mapAlways is false.
        """
        if (originals.forall(sym => (ttmap.mapType(sym.info) is sym.info) and not (ttmap.oldOwners `contains` sym.owner)) and not mapAlways):
            originals
        else:
            val copies: List[Symbol] =
                originals.traverse: original =>
                    yield:
                        odenot = original.denot
                        original.copy(
                            owner = ttmap.mapOwner(odenot.owner),
                            flags = odenot.flags &~ Touched,
                            info = NoCompleter,
                            privateWithin = ttmap.mapOwner(odenot.privateWithin),
                            coord = original.coord
                        )

            ttmap1 = ttmap.withSubstitution(originals, copies)
            originals.lazyZip(copies).foreach: (original, copy) =>
                odenot = original.denot

                completer =
                    new LazyType:
                        def complete(denot: SymDenotation)(using Context): Unit =
                            oinfo =
                                match original.info:
                                case ClassInfo(pre, _, parents, decls, selfInfo):
                                    assert(original.isClass)
                                    parents1 = parents.mapConserve(ttmap.mapType)
                                    otypeParams = original.typeParams
                                    if otypeParams.isEmpty: ClassInfo(pre, copy.asClass, parents1, decls.cloneScope, selfInfo)
                                    else:
                                        # copy type params, enter other definitions unchanged
                                        # type parameters need to be copied early, since other type
                                        # computations depend on them.
                                        decls1 = newScope
                                        newTypeParams = mapSymbols(original.typeParams, ttmap1, mapAlways = True)
                                        newTypeParams.foreach(decls1.enter)
                                        for sym in decls: if not sym.`is`(TypeParam): decls1.enter(sym)
                                        parents2 = parents1.map(_.substSym(otypeParams, newTypeParams))

                                        selfInfo1 =
                                            match selfInfo:
                                            case (selfInfo: Type): selfInfo.substSym(otypeParams, newTypeParams)
                                            case _: selfInfo

                                        ClassInfo(pre, copy.asClass, parents2, decls1, selfInfo1)
                                case oinfo: oinfo

                            denot.info := oinfo  # needed as otherwise we won't be able to go from Sym -> parents & etc
                            # Note that this is a hack, but hack commonly used in Dotty
                            # The same thing is done by other completers all the time
                            denot.info := ttmap1.mapType(oinfo)
                            denot.annotations := odenot.annotations.mapConserve(ttmap1.apply)
                end completer

                copy.info := completer
                match copy.denot:
                case (cd: ClassDenotation):
                    cd.registeredCompanion := original.registeredCompanion.subst(originals, copies)
                case _: ()
            copies.foreach(_.ensureCompleted())  # avoid memory leak
            # Update Child annotations of classes encountered previously to new values
            # if some child is among the mapped symbols
            for orig in ttmap1.substFrom:
                if orig.`is`(Sealed) and orig.children.exists(originals.contains):
                    sealedCopy = orig.subst(ttmap1.substFrom, ttmap1.substTo)
                    sealedCopy.annotations := sealedCopy.annotations.mapConserve(ttmap1.apply)
            copies

    object TermSymbols:
        """ Matches lists of term symbols, including the empty list.
            All symbols in the list are assumed to be of the same kind.
        """
        def unapply(xs: List[Symbol])(using Context): Option[List[TermSymbol]] =
            match xs:
            case (x: Symbol) :: _ if x.isType: `None`
            case _: Some(xs.asInstanceOf[List[TermSymbol]])

    object TypeSymbols:
        """ Matches lists of type symbols, excluding the empty list.
            All symbols in the list are assumed to be of the same kind.
        """
        def unapply(xs: List[Symbol])(using Context): Option[List[TypeSymbol]] =
            match xs:
            case (x: Symbol) :: _ if x.isType: Some(xs.asInstanceOf[List[TypeSymbol]])
            case _: `None`

    type DontUseSymbolOnSymbol

    # ----- Locating predefined symbols ----------------------------------------

    def requiredPackage(path: PreName)(using Context): TermSymbol =
        name = path.toTermName
        staticRef(name, isPackage = True).requiredSymbol("package", name)(_.`is`(Package)).asTerm

    def requiredPackageRef(path: PreName)(using Context): TermRef = requiredPackage(path).termRef

    def requiredClass(path: PreName)(using Context): ClassSymbol =
        name = path.toTypeName
        match staticRef(name).requiredSymbol("class", name)(_.isClass):
        case (cls: ClassSymbol): cls
        case sym: defn.AnyClass

    def requiredClass[T](using evidence: ClassTag[T], ctx: Context): Symbol =
        requiredClass(evidence.runtimeClass.getName)

    def requiredClassRef(path: PreName)(using Context): TypeRef = requiredClass(path).typeRef

    def getClassIfDefined(path: PreName)(using Context): Symbol =
        """ Get ClassSymbol if class is either defined in current compilation run
            or present on classpath. Returns NoSymbol otherwise.
        """
        staticRef(path.toTypeName, generateStubs = False).disambiguate(_.isClass).symbol

    def getClassesIfDefined(paths: List[PreName])(using Context): List[ClassSymbol] =
        """ Get a List of ClassSymbols which are either defined in current compilation
            run or present on classpath.
        """
        paths.map(getClassIfDefined).filter(_.exists).map(_.asInstanceOf[ClassSymbol])

    def getPackageClassIfDefined(path: PreName)(using Context): Symbol =
        """ Get ClassSymbol if package is either defined in current compilation run
            or present on classpath. Returns NoSymbol otherwise.
        """
        staticRef(path.toTypeName, isPackage = True, generateStubs = False).disambiguate(_.`is`(PackageClass)).symbol

    def requiredModule(path: PreName)(using Context): TermSymbol =
        name = path.toTermName
        staticRef(name).requiredSymbol("object", name)(_.`is`(Module)).asTerm

    def requiredMagicModule(path: String)(using Context): Symbol =
        """ The module named `path` from the Magic library.

            We cannot use `requiredModule` here: if `path` is not on the classpath,
            `missingHook` enters an empty *package* of that name, and a package is a
            module, so `requiredModule` accepts it. The failure then only surfaces at
            each use site, as "package <path> does not have a member method <name>".
        """
        sym = getModuleIfDefined(path)
        if not sym.exists or sym.`is`(Package):
            raise:
                TypeError:
                    em"Could not find object {path} from the Magic library.\n                          |Make sure the Magic library is on the classpath."
        sym

    def getModuleIfDefined(path: PreName)(using Context): Symbol =
        """ Get module symbol if the module is either defined in current compilation run
            or present on classpath. Returns NoSymbol otherwise.
        """
        staticRef(path.toTermName, generateStubs = False).disambiguate(_.`is`(Module)).symbol

    def requiredModuleRef(path: PreName)(using Context): TermRef = requiredModule(path).termRef

    def requiredMethod(path: PreName)(using Context): TermSymbol =
        name = path.toTermName
        staticRef(name).requiredSymbol("method", name)(_.`is`(Method)).asTerm

    def requiredMethodRef(path: PreName)(using Context): TermRef = requiredMethod(path).termRef
