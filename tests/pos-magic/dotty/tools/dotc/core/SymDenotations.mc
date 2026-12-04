# package dotty.tools
# package dotc
# package core
from .TypeErrors import CyclicReference, TypeError
from .Periods import *
from .Contexts import *
from .Symbols import *
from .Denotations import *
from .Names import *
from .NameOps import *
from .Annotations import *
from .Types import *
from .Flags import *
from .Decorators import *
from .DenotTransformers import *
from .StdNames import *
from .Scopes import *
from .NameOps import *
from .NameKinds import *
from .Phases import Phase, typerPhase, unfusedPhases
from .Constants import Constant
from .TypeApplications import TypeParamInfo
from .Scopes import Scope
from .dotty.tools.io import AbstractFile
from .Decorators import *
from .ast import *
from .ast.Trees import LambdaTypeTree, TypeBoundsTree
from .Trees import Literal
from .Variances import Variance
from .annotation import tailrec
from .util import SimpleIdentityMap
from .util import Stats
from java.util import WeakHashMap
from .config import Config
from .reporting import *
from .reporting.messages import BadSymbolicReference
from .reporting.Diagnostic import LoadingFailure
from .collection import mutable
from .cc import CapturingType
from .cc.CaptureOps import derivedCapturingType, stripCapturing
from scala.annotation.internal import sharable
from scala.compiletime import uninitialized
from .dotty.tools.dotc.transform import Specialization

object SymDenotations:
    into open class SymDenotation #[private[SymDenotations]]# (symbol: Symbol, val maybeOwner: Symbol, val name: Name, initFlags: FlagSet, initInfo: Type, initPrivateWithin: Symbol = NoSymbol) extends SingleDenotation(symbol, initInfo, name.isTypeName):
        """ A sym-denotation represents the contents of a definition
            during a period.
        """
        #assert(symbol.id != 4940, name)

        override open def hasUniqueSym: Boolean = exists
        #[* Debug only
        override def validFor_=(p: Period) = {
          super.validFor_=(p)
        }
        ]#
        if (Config.checkNoSkolemsInInfo): assertNoSkolems(initInfo)
        # ------ Getting and setting fields -----------------------------

        private var myFlags: FlagSet := adaptFlags(initFlags)
        private var myPrivateWithin: Symbol := initPrivateWithin
        private var myAnnotations: List[Annotation] := Nil
        private var myParamss: List[List[Symbol]] := Nil

        open def owner: Symbol = maybeOwner
        """ The owner of the symbol; overridden in NoDenotation"""

        def flags(using Context): FlagSet =
            ensureCompleted()
            myFlags
        """ The flag set"""

        private[dotc] def flagsUNSAFE: FlagSet = myFlags
        """ The flag set without forcing symbol completion.
            Should be used only for printing.
        """

        def flagsString(using Context): String = flags.flagsString

        private def adaptFlags(flags: FlagSet) = if (isType): flags.toTypeFlags else: flags.toTermFlags
        """ Adapt flag set to this denotation's term or type nature"""

        def flags_=(flags: FlagSet): Unit =
            """ Update the flag set"""
            myFlags := adaptFlags(flags)

        def setFlag(flags: FlagSet): Unit = myFlags |= flags
        """ Set given flags(s) of this denotation"""

        def resetFlag(flags: FlagSet): Unit = myFlags &~= flags
        """ Unset given flags(s) of this denotation"""

        def setNoInitsFlags(parentFlags: FlagSet, bodyFlags: FlagSet): Unit =  # no parents are initialized from a trait
            """ Set applicable flags in {NoInits, PureInterface}
                @param  parentFlags  The flags that match the class or trait's parents
                @param  bodyFlags    The flags that match the class or trait's body
            """
            setFlag:
                if (myFlags.`is`(Trait)): NoInitsInterface & bodyFlags else: NoInits & bodyFlags & parentFlags

        def setStableConstructor()(using Context): Unit =
            ctorStable = if myFlags.`is`(Trait): myFlags.`is`(NoInits) else: isNoInitsRealClass
            if ctorStable: primaryConstructor.setFlag(StableRealizable)

        open def isCurrent(fs: FlagSet)(using Context): Boolean =
            def knownFlags(info: Type): FlagSet =
                match info:
                case (_: SymbolLoader) | (_: ModuleCompleter): FromStartFlags
                case _: AfterLoadFlags

            not myInfo.isInstanceOf[LazyType] or fs <= knownFlags(myInfo)

        def relevantFlagsFor(fs: FlagSet)(using Context) = if (isCurrent(fs)): myFlags else: flags

        def `is`(flag: Flag)(using Context): Boolean =
            """ Has this denotation one of given flag set?"""
            (if (isCurrent(flag)): myFlags else: flags).`is`(flag)

        def isOneOf(fs: FlagSet)(using Context): Boolean =
            """ Has this denotation one of the flags in `fs` set?"""
            (if (isCurrent(fs)): myFlags else: flags).isOneOf(fs)

        def `is`(flag: Flag, butNot: FlagSet)(using Context): Boolean =
            """ Has this denotation the given flag set, whereas none of the flags
                in `butNot` are set?
            """
            (if (isCurrent(flag) and isCurrent(butNot)): myFlags else: flags).`is`(flag, butNot)

        def isOneOf(fs: FlagSet, butNot: FlagSet)(using Context): Boolean =
            """ Has this denotation one of the flags in `fs` set, whereas none of the flags
                in `butNot` are set?
            """
            (if (isCurrent(fs) and isCurrent(butNot)): myFlags else: flags).isOneOf(fs, butNot)

        def isAllOf(fs: FlagSet)(using Context): Boolean =
            """ Has this denotation all of the flags in `fs` set?"""
            (if (isCurrent(fs)): myFlags else: flags).isAllOf(fs)

        def isAllOf(fs: FlagSet, butNot: FlagSet)(using Context): Boolean =
            """ Has this denotation all of the flags in `fs` set, whereas none of the flags
                in `butNot` are set?
            """
            (if (isCurrent(fs) and isCurrent(butNot)): myFlags else: flags).isAllOf(fs, butNot)

        def infoOrCompleter: Type = myInfo
        """ The type info, or, if symbol is not yet completed, the completer"""

        def unforcedInfo: Option[Type] =
            """ Optionally, the info if it is completed"""
            match myInfo:
            case (myInfo: LazyType): `None`
            case _: Some(myInfo)

        def completeFrom(completer: LazyType)(using Context): Unit =
            if completer.needsCompletion(self):
                if (Config.showCompletions):
                    println(i"{"  " * indent}completing {if (isType): "type" else: "val"} {name}")
                    indent += 1
                    if myFlags.`is`(Touched): raise CyclicReference(self)(using ctx.withOwner(symbol))
                    myFlags |= Touched
                    # completions.println(s"completing ${this.debugString}")
                    try: atPhase(validFor.firstPhaseId)(completer.complete(self))
                    except CyclicReference as ex:
                        println(s"error while completing {self.debugString}")
                        raise ex
                    finally:
                        indent -= 1
                        println(i"{"  " * indent}completed {if (isType): "type" else: "val"} {name} in {owner}")
                else:
                    CyclicReference.trace("compute the signature of ", symbol):
                        if myFlags.`is`(Touched): raise CyclicReference(self)(using ctx.withOwner(symbol))
                        myFlags |= Touched
                        atPhase(validFor.firstPhaseId)(completer.complete(self))

        #[protected[dotc]]# open def info_=(tp: Type): Unit =
            #[ // DEBUG
             def illegal: String = s"illegal type for $this: $tp"
            if (this is Module) // make sure module invariants that allow moduleClass and sourceModule to work are kept.
              tp match {
                case tp: ClassInfo => assert(tp.selfInfo.isInstanceOf[TermRefBySym], illegal)
                case tp: NamedType => assert(tp.isInstanceOf[TypeRefBySym], illegal)
                case tp: ExprType => assert(tp.resultType.isInstanceOf[TypeRefBySym], illegal)
                case _ =>
              }
            ]#
            if (Config.checkNoSkolemsInInfo): assertNoSkolems(tp)
            myInfo := tp

        open def effectiveName(using Context): Name =
            """ The name, except
                 - if this is a module class, strip the module class suffix
                 - if this is a companion object with a clash-avoiding name, strip the
                   "avoid clash" suffix
            """
            if (self.`is`(ModuleClass)): name.stripModuleClassSuffix else: name

        @tailrec def privateWithin(using Context): Symbol =
            """ The privateWithin boundary, NoSymbol if no boundary is given."""
            match myInfo:
            case (myInfo: ModuleCompleter):
                # Instead of completing the ModuleCompleter, we can get `privateWithin`
                # directly from the module class, which might require less completions.
                myInfo.moduleClass.privateWithin
            case (_: SymbolLoader):
                # Completing a SymbolLoader might call `setPrivateWithin()`
                completeOnce()
                privateWithin
            case _:
                # Otherwise, no completion is necessary, see the preconditions of `markAbsent()`.
                myPrivateWithin

        #[protected[dotc]]# def setPrivateWithin(pw: Symbol)(using Context): Unit =
            """ Set privateWithin, prefer setting it at symbol-creation time instead if
                possible.
                @pre `isCompleting` is false, or this is a ModuleCompleter or SymbolLoader
            """
            if (isCompleting):
                assert(
                    myInfo.isInstanceOf[ModuleCompleter | SymbolLoader],
                    s"Illegal call to `setPrivateWithin({pw})` while completing {self} using completer {myInfo}"
                )
            myPrivateWithin := pw

        def annotations(using Context): List[Annotation] =
            """ The annotations of this denotation"""
            ensureCompleted()
            myAnnotations

        def annotationsUNSAFE(using Context): List[Annotation] = myAnnotations
        """ The annotations without ensuring that the symbol is completed.
            Used for diagnostics where we don't want to force symbols.
        """

        def annotations_=(annots: List[Annotation]): Unit =
            """ Update the annotations of this denotation"""
            myAnnotations := annots

        def hasAnnotation(cls: Symbol)(using Context): Boolean =
            """ Does this denotation have an annotation matching the given class symbol?"""
            dropOtherAnnotations(annotations, cls).nonEmpty

        def transformAnnotations(f: Annotation => Annotation)(using Context): Unit =
            """ Apply transform `f` to all annotations of this denotation"""
            annotations := annotations.mapConserve(f)

        def filterAnnotations(p: Annotation => Boolean)(using Context): Unit =
            """ Keep only those annotations that satisfy `p`"""
            annotations := annotations.filterConserve(p)

        open def annotationsCarrying(meta: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty, andAlso: Set[Symbol] = Set.empty)(using Context): List[Annotation] =
            annotations.filterConserve: annot =>
                annot.hasOneOfMetaAnnotation(meta, orNoneOf = orNoneOf) or andAlso.contains(annot.symbol)

        open def keepAnnotationsCarrying(phase: DenotTransformer, meta: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty, andAlso: Set[Symbol] = Set.empty)(using Context): Unit =
            updateAnnotationsAfter(phase, annotationsCarrying(meta, orNoneOf, andAlso))

        open def updateAnnotationsAfter(phase: DenotTransformer, annots: List[Annotation])(using Context): Unit =
            if annots `ne` annotations:
                cpy = copySymDenotation()
                cpy.annotations := annots
                cpy.installAfter(phase)

        def getAnnotation(cls: Symbol)(using Context): Option[Annotation] =
            """ Optionally, the annotation matching the given class symbol"""
            match dropOtherAnnotations(annotations, cls):
            case annot :: _: Some(annot)
            case nil: `None`

        def unforcedAnnotation(cls: Symbol)(using Context): Option[Annotation] =
            """ The same as getAnnotation, but without ensuring
                that the symbol carrying the annotation is completed
            """
            match dropOtherAnnotations(myAnnotations, cls):
            case annot :: _: Some(annot)
            case nil: `None`

        def addAnnotation(annot: Annotation): Unit =
            """ Add given annotation to the annotations of this denotation"""
            annotations := annot :: myAnnotations

        def addAnnotation(cls: ClassSymbol)(using Context): Unit =
            """ Add the given annotation without parameters to the annotations of this denotation"""
            addAnnotation(Annotation(cls, symbol.span))

        def removeAnnotation(cls: Symbol)(using Context): Unit =
            """ Remove annotation with given class from this denotation"""
            annotations := myAnnotations.filterNot(_.matches(cls))

        def updateAnnotation(annot: Annotation)(using Context): Unit =
            """ Remove any annotations with same class as `annot`, and add `annot`"""
            removeAnnotation(annot.symbol)
            addAnnotation(annot)

        def addAnnotations(annots: IterableOnce[Annotation])(using Context): Unit =
            """ Add all given annotations to this symbol"""
            annots.iterator.foreach(addAnnotation)

        @tailrec private def dropOtherAnnotations(anns: List[Annotation], cls: Symbol)(using Context): List[Annotation] =
            match anns:
            case ann :: rest: if ann.matches(cls): anns else: dropOtherAnnotations(rest, cls)
            case Nil: Nil

        def rawParamss: List[List[Symbol]] = myParamss
        """ If this is a method, the parameter symbols, by section.
            Both type and value parameters are included. Empty sections are skipped.
        """

        def rawParamss_=(pss: List[List[Symbol]]): Unit = myParamss := pss

        def setParamss(paramss: List[List[Symbol]])(using Context): Unit =
            rawParamss := paramss.filterConserve(not _.isEmpty)

        def setParamssFromDefs(paramss: List[tpd.ParamClause])(using Context): Unit =
            setParamss(paramss.map(_.map(_.symbol)))

        def paramSymss(using Context): List[List[Symbol]] =
            """ The symbols of each type parameter list and value parameter list of this
                method, or Nil if this isn't a method.

                Makes use of `rawParamss` when present, or constructs fresh parameter symbols otherwise.
                This method can be allocation-heavy.
            """
            def recurWithParamss(info: Type, paramss: List[List[Symbol]]): List[List[Symbol]] =
                match info:
                case (info: LambdaType):
                    if info.paramNames.isEmpty: Nil :: recurWithParamss(info.resType, paramss)
                    else: paramss.head :: recurWithParamss(info.resType, paramss.tail)
                case _: Nil

            def recurWithoutParamss(info: Type): List[List[Symbol]] =
                match info:
                case (info: LambdaType):
                    commonFlags =
                        if info.isContextualMethod: Given | SyntheticParam
                        else if info.isImplicitMethod: Implicit | SyntheticParam
                        else: SyntheticParam

                    params =
                        info.paramNames.lazyZip(info.paramInfos).map: (pname, ptype) =>
                            flags = if ptype.hasAnnotation(defn.ErasedParamAnnot): commonFlags | Erased else: commonFlags
                            newSymbol(symbol, pname, flags, ptype)

                    prefs = params.map(_.namedType)
                    for param in params: param.info := param.info.substParams(info, prefs)
                    params :: recurWithoutParamss(info.instantiate(prefs))
                case _: Nil

            ensureCompleted()
            if rawParamss.isEmpty: recurWithoutParamss(info) else: recurWithParamss(info, rawParamss)
        end paramSymss

        def extensionParam(using Context): Symbol =
            """ The extension parameter of this extension method
                @pre this symbol is an extension method
            """
            def leadParam(paramss: List[List[Symbol]]): Symbol =
                match paramss:
                case (param :: _) :: paramss1 if param.isType: leadParam(paramss1)
                case _ :: (snd :: Nil) :: _ if name.isRightAssocOperatorName: snd
                case (fst :: Nil) :: _: fst
                case _: NoSymbol

            assert(isAllOf(ExtensionMethod))
            ensureCompleted()
            leadParam(rawParamss)

        def isCompleted: Boolean = not myInfo.isInstanceOf[LazyType]
        """ The denotation is completed: info is not a lazy type and attributes have defined values"""

        def isCompleting: Boolean = myFlags.`is`(Touched) and not isCompleted
        """ The denotation is in train of being completed"""

        def completer: LazyType = myInfo.asInstanceOf[LazyType]
        """ The completer of this denotation. @pre: Denotation is not yet completed"""

        def completeOnce()(using Context): Unit =
            """ If this denotation is not completed, run the completer.
                The resulting info might be another completer.

                @see ensureCompleted
            """
            match myInfo:
            case (myInfo: LazyType): completeFrom(myInfo)
            case _: ()

        def ensureCompleted()(using Context): Unit = info
        """ Make sure this denotation is fully completed.

            @see completeOnce
        """

        def unforcedDecls(using Context): Scope =
            """ The symbols defined in this class or object.
                Careful! This does not force the type, so is compilation order dependent.
                This method should be used only in the following circumstances:

                1. When accessing type parameters or type parameter accessors (both are entered before
                   completion).
                2. When obtaining the current scope in order to enter, rename or delete something there.
                3. When playing it safe in order not to raise CylicReferences, e.g. for printing things
                   or taking more efficient shortcuts (e.g. the stillValid test).
            """
            match myInfo:
            case (cinfo: LazyType):
                knownDecls = cinfo.decls
                if (knownDecls `ne` EmptyScope): knownDecls
                else:
                    completeOnce()
                    unforcedDecls
            case _: info.decls

        private[core] def currentPackageDecls(using Context): MutableScope =
            """ If this is a package class, the symbols entered in it
                before it is completed. (this is needed to eagerly enter synthetic
                aliases such as AnyRef into a package class without forcing it.
                Right now, the only usage is for the AnyRef alias in Definitions.
            """
            match myInfo:
            case (pinfo: SymbolLoaders.PackageLoader): pinfo.currentDecls
            case _: unforcedDecls.openForMutations

        open def opaqueToBounds(info: Type, rhs: tpd.Tree, tparams: List[TypeSymbol])(using Context): Type =
            """ If this is an opaque alias, replace the right hand side `info`
                by appropriate bounds and store `info` in the refinement of the
                self type of the enclosing class.
                Otherwise return `info`

                @param info    Is assumed to be a (lambda-abstracted) right hand side TypeAlias
                               of the opaque type definition.
                @param rhs     The right hand side tree of the type definition
                @param tparams The type parameters with which the right-hand side bounds should be abstracted
            """
            def setAlias(tp: Type) =
                def recur(_self_ : Type): Unit =
                    match _self_ :
                    case RefinedType(parent, name, rinfo):
                        match rinfo:
                        case TypeAlias(lzy: LazyRef) if name == self.name:
                            if not lzy.completed: lzy.update(tp) else: raise CyclicReference(self)
                        case _: recur(parent)

                recur(owner.asClass.givenSelfType)
            end setAlias

            def bounds(t: tpd.Tree): TypeBounds =
                match t:
                case LambdaTypeTree(tparams, body): bounds(body)
                case TypeBoundsTree(lo, hi, alias):
                    assert(not alias.isEmpty)
                    TypeBounds(lo.tpe, hi.tpe)
                case _: TypeBounds.empty

            match info:
            case (info: AliasingBounds) if isOpaqueAlias and owner.isClass:
                setAlias(info.alias)
                HKTypeLambda.boundsFromParams(tparams, bounds(rhs))
            case _: info
        end opaqueToBounds

        # ------ Names ----------------------------------------------

        def expandedName(using Context): Name =
            """ The expanded name of this denotation."""
            if name.`is`(ExpandedName) or isConstructor: name else: name.expandedName(initial.owner)

        # need to use initial owner to disambiguate, as multiple private symbols with the same name
        # might have been moved from different origins into the same class

        def originalName(using Context): Name = initial.effectiveName
        """ The effective name with which the denoting symbol was created"""

        def originalOwner(using Context): Symbol = initial.maybeOwner
        """ The owner with which the denoting symbol was created."""

        open def fullNameSeparated(kind: QualifiedNameKind)(using Context): Name =
            """ The encoded full path name of this denotation, where outer names and inner names
                are separated by `separator` strings as indicated by the given name kind.
                Drops package objects. Represents each term in the owner chain by a simple `_$`.
            """
            maybeOwner.fullNameSeparated(kind, kind, name)

        open def fullNameSeparated(prefixKind: QualifiedNameKind, kind: QualifiedNameKind, name: Name)(using Context): Name =
            """ The encoded full path name of this denotation (separated by `prefixKind`),
                followed by the separator implied by `kind` and the given `name`.
                Drops package objects. Represents each term in the owner chain by a simple `_$`.
            """
            if (symbol == NoSymbol or isEffectiveRoot or kind == FlatName and `is`(PackageClass)): name
            else:
                var filler := ""
                var encl := symbol
                while (not encl.isClass and not encl.isPackageObject):
                    encl := encl.owner
                    filler += "_$"
                var prefix := encl.fullNameSeparated(prefixKind)
                if (kind.separator == "$"):
                    # duplicate scalac's behavior: don't write a double '$$' for module class members.
                    prefix := prefix.exclude(ModuleClassName)
                # avoid the need to capture `filler` and `encl` through ObjectRefs since they're vars
                immFiller = filler
                immEncl = encl

                def qualify(n: SimpleName) =
                    qn = kind(prefix.toTermName, if (immFiller.isEmpty): n else: termName(immFiller + n))
                    if kind == FlatName and not immEncl.`is`(JavaDefined): qn.compactified else: qn

                fn =
                    name.replaceDeep:
                        case (n: SimpleName): qualify(n)

                if name.isTypeName: fn.toTypeName else: fn.toTermName

        open def flatName(using Context): Name = fullNameSeparated(FlatName)
        """ The encoded flat name of this denotation, where joined names are separated by `separator` characters."""

        open def fullName(using Context): Name = fullNameSeparated(QualifiedName)
        """ `fullName` where `.' is the separator character"""

        open def binaryClassName(using Context): String =
            """ The fully qualified name on the JVM of the class corresponding to this symbol."""
            builder = new StringBuilder
            pkg = enclosingPackageClass
            if not pkg.isEffectiveRoot:
                builder.append(pkg.fullName.mangledString)
                builder.append(".")
            flatName = self.flatName

            # Some companion objects are fake (that is, they're a compiler fiction
            # that doesn't correspond to a class that exists at runtime), this
            # can happen in two cases:
            # - If a Java class has static members.
            # - If we create constructor proxies for a class (see NamerOps#addConstructorProxies).
            #
            # In both cases it's may be vital that we don't return the object name.
            # For instance, sending it to zinc: when sbt is restarted, zinc will inspect the binary
            # dependencies to see if they're still on the classpath, if it
            # doesn't find them it will invalidate whatever referenced them, so
            # any reference to a fake companion will lead to extra recompilations.
            # Instead, use the class name since it's guaranteed to exist at runtime.
            clsFlatName =
                if isOneOf(JavaDefined | PhantomSymbol): flatName.stripModuleClassSuffix else: flatName

            builder.append(clsFlatName.mangledString)
            builder.toString

        private var myTargetName: Name | Null := None

        private def computeTargetName(targetNameAnnot: Option[Annotation])(using Context): Name =
            match targetNameAnnot:
            case Some(ann):
                match ann.arguments:
                case Literal(Constant(str: String)) :: Nil:
                    if isType: if `is`(ModuleClass): str.toTypeName.moduleClassName else: str.toTypeName
                    else: str.toTermName
                case _: name
            case _: name

        open def setTargetName(name: Name): Unit = myTargetName := name

        open def hasTargetName(name: Name)(using Context): Boolean =
            # Don't bother looking at annotations if we're looking for a name that will always match
            name.isEmpty or targetName.matchesTargetName(name)

        open def targetName(using Context): Name =
            """ The name given in a `@targetName` annotation if one is present, `name` otherwise"""
            if myTargetName == None:
                val carrier: SymDenotation = if isAllOf(ModuleClass | Synthetic): companionClass else: self

                targetNameAnnot =  # annotations have been set already in this case
                    if carrier.isCompleting: carrier.unforcedAnnotation(defn.TargetNameAnnot)
                    else: carrier.getAnnotation(defn.TargetNameAnnot)

                myTargetName := computeTargetName(targetNameAnnot)
                if name.`is`(SuperAccessorName):
                    myTargetName := myTargetName.nn.unmangle(List(ExpandedName, SuperAccessorName, ExpandPrefixName))
            myTargetName.nn

        # ----- Tests -------------------------------------------------

        def isClass: Boolean = isInstanceOf[ClassDenotation]
        """ Is this denotation a class?"""

        def isRealClass(using Context): Boolean = isClass and not `is`(Trait)
        """ Is this denotation a non-trait class?"""

        def asClass: ClassDenotation = asInstanceOf[ClassDenotation]
        """ Cast to class denotation"""

        open def isError: Boolean = False
        """ is this symbol the result of an erroneous definition?"""

        private def setAbsentInfo(): Unit =
            if (isCompleting):
                assert(
                    myInfo.isInstanceOf[ModuleCompleter | SymbolLoader],
                    s"Illegal attempt to mark {self} absent while completing using completer {myInfo}"
                )
            myInfo := NoType

        def markAbsent()(using Context): Unit =
            """ Make denotation not exist.
                @pre `isCompleting` is false, or this is a ModuleCompleter or SymbolLoader
            """
            wasAbsent = myInfo `eq` NoType
            setAbsentInfo()
            if not wasAbsent and (ctx `ne` NoContext) and (symbol `ne` NoSymbol):
                failures = ctx.retainedSymbolLoadingFailures
                if failures != None: failures.remove(symbol)

        private[core] def markLoadFailed(failure: LoadingFailure)(using Context): Unit =
            """ Mark this symbol absent and retain the loading failure when retention is enabled."""
            setAbsentInfo()
            failures = ctx.retainedSymbolLoadingFailures
            if failures != None: failures(symbol) := failure

        @tailrec def isAbsent(canForce: Boolean = True)(using Context): Boolean =
            """ Is symbol known to not exist?
                @param canForce  If true, force the info to avoid a false negative. In contexts that
                                 retain loading failures, report the failure for an absent symbol.
            """
            match myInfo:
            case (myInfo: ModuleCompleter):
                # Instead of completing the ModuleCompleter, we can check whether
                # the module class is absent, which might require less completions.
                myInfo.moduleClass.isAbsent(canForce)
            case (_: SymbolLoader) if canForce:
                # Completing a SymbolLoader might call `markAbsent()`
                completeOnce()
                isAbsent(canForce)
            case _:
                # Otherwise, no completion is necessary, see the preconditions of `markAbsent()`.
                absent = myInfo `eq` NoType
                if absent and canForce and (ctx `ne` NoContext) and (symbol `ne` NoSymbol):
                    failures = ctx.retainedSymbolLoadingFailures
                    if failures != None: failures.get(symbol).foreach(report.loadingError)
                absent or (`is`(Invisible) and not ctx.mode.`is`(Mode.ResolveFromTASTy)) and ctx.isTyper
                or `is`(ModuleVal, butNot = Package) and moduleClass.isAbsent(canForce)

        def isRoot: Boolean =
            """ Is this symbol the root class or its companion object?"""
            (maybeOwner `eq` NoSymbol) and (name.toTermName == nme.ROOT or name == nme.ROOTPKG)

        def isEmptyPackage(using Context): Boolean =
            """ Is this symbol the empty package class or its companion object?"""
            name.toTermName == nme.EMPTY_PACKAGE and owner.isRoot

        def isEffectiveRoot(using Context): Boolean = isRoot or isEmptyPackage
        """ Is this symbol the empty package class or its companion object?"""

        def isAnonymousClass(using Context): Boolean =
            """ Is this symbol an anonymous class?"""
            isClass and initial.name.isAnonymousClassName

        def isSpecializedTraitInterface(using Context): Boolean =
            """ Is this symbol an specialized trait interface?"""
            isClass and name.isSpecializedTraitInterfaceName

        def isSpecializedTraitImplementationClass(using Context): Boolean =
            """ Is this symbol an specialized trait implementation class?"""
            isClass and name.isSpecializedTraitImplementationName

        def isRawSpecializedTraitImplementationClass(using Context): Boolean =
            """ Is this symbol a specialized trait implementation class that
               was generated from a specialization using only top classes / Nothing
               and is therefore not subject to a specialized interface
            """
            isClass and name.isSpecializedTraitImplementationName

        def isAnonymousFunction(using Context): Boolean =
            self.symbol.`is`(Method) and initial.name.isAnonymousFunctionName

        def isAnonymousModuleVal(using Context): Boolean =
            self.symbol.`is`(ModuleVal) and initial.name.isAnonymousClassName

        def isValueClassConvertMethod(using Context): Boolean =
            """ Is this a synthetic method that represents conversions between representations of a value class
                These methods are generated in ExtensionMethods
                and used in ElimErasedValueType.
            """
            name.toTermName == nme.U2EVT or name.toTermName == nme.EVT2U

        open def isPrimitiveValueClass(using Context): Boolean =
            """ Is symbol a primitive value class?"""
            maybeOwner == defn.ScalaPackageClass and defn.ScalaValueClasses().contains(symbol)

        open def isNumericValueClass(using Context): Boolean =
            """ Is symbol a primitive numeric value class?"""
            maybeOwner == defn.ScalaPackageClass and defn.ScalaNumericValueClasses().contains(symbol)

        open def isNotRuntimeClass(using Context): Boolean = defn.NotRuntimeClasses `contains` symbol
        """ Is symbol a class for which no runtime representation exists?"""

        def isRefinementClass(using Context): Boolean =
            """ Is this symbol a class representing a refinement? These classes
                are used only temporarily in Typer and Unpickler as an intermediate
                step for creating Refinement types.
            """
            name == tpnme.REFINE_CLASS

        open def isPackageObject(using Context): Boolean =
            """ Is this symbol a package object or its module class?"""
            name.isPackageObjectName and owner.`is`(Package) and self.`is`(Module)

        open def isTopLevelDefinitionsObject(using Context): Boolean =
            """ Is this symbol a package object containing top-level definitions?"""
            name.isTopLevelPackageObjectName and owner.`is`(Package) and self.`is`(Module)

        open def isWrappedToplevelDef(using Context): Boolean =
            """ Is this symbol a toplevel definition in a package object?"""
            not isConstructor and owner.isPackageObject

        def isAliasType(using Context): Boolean =
            """ Is this symbol an alias type?"""
            isAbstractOrAliasType and not isAbstractOrParamType

        def isAbstractOrAliasType: Boolean = isType and not isClass
        """ Is this symbol an abstract or alias type?"""

        def isAbstractOrParamType(using Context): Boolean = self.isOneOf(DeferredOrTypeParam)
        """ Is this symbol an abstract type or type parameter?"""

        open def isOpaqueAlias(using Context): Boolean = `is`(Opaque) and not isClass
        """ Is this symbol a user-defined opaque alias type?"""

        open def containsOpaques(using Context): Boolean = `is`(Opaque) and isClass
        """ Is this symbol a module that contains opaque aliases?"""

        open def seesOpaques(using Context): Boolean =
            containsOpaques or `is`(Module, butNot = Package) and owner.seesOpaques

        open def isProvisional(using Context): Boolean = flagsUNSAFE.`is`(Provisional)  # do not force the info to check the flag

        def isSelfSym(using Context): Boolean =
            """ Is this the denotation of a self symbol of some class?
                This is the case if one of two conditions holds:
                1. It is the symbol referred to in the selfInfo part of the ClassInfo
                   which is the type of this symbol's owner.
                2. This symbol is owned by a class, it's selfInfo field refers to a type
                   (indicating the self definition does not introduce a name), and the
                   symbol's name is "_".
                TODO: Find a more robust way to characterize self symbols, maybe by
                     spending a Flag on them?
            """
            if not ctx.isBestEffort or exists:
                match owner.infoOrCompleter:
                case ClassInfo(_, _, _, _, selfInfo):
                    selfInfo == symbol or selfInfo.isInstanceOf[Type] and name == nme.WILDCARD
                case _: False
            else: False

        def isContainedIn(boundary: Symbol)(using Context): Boolean =
            """ Is this definition contained in `boundary`?
                Same as `ownersIterator contains boundary` but more efficient.
            """
            def recur(sym: Symbol): Boolean =
                if (sym `eq` boundary): True
                else if (sym `eq` NoSymbol): False
                else if (sym.`is`(PackageClass) and not boundary.`is`(PackageClass)): False
                else: recur(sym.owner)

            recur(symbol)

        def isProperlyContainedIn(boundary: Symbol)(using Context): Boolean =
            symbol != boundary and isContainedIn(boundary)

        def isStatic(using Context): Boolean =
            """ Is this denotation static (i.e. with no outer instance)?"""
            (if (maybeOwner `eq` NoSymbol): isRoot else: maybeOwner.originDenotation.isStaticOwner)
            or myFlags.`is`(JavaStatic)

        def isStaticOwner(using Context): Boolean =
            """ Is this a package class or module class that defines static symbols?"""
            myFlags.`is`(ModuleClass) and (myFlags.`is`(PackageClass) or isStatic)

        def isJavaStaticsClass(using Context): Boolean =
            isAllOf(JavaDefined | ModuleClass, butNot = PackageClass)

        def protectedOwner(using Context): Symbol =
            """ The class whose subclasses may access this symbol if it is protected (for Java statics, their class)"""
            if owner.isJavaStaticsClass: owner.companionClass else: owner

        def isJavaStaticAccessedInTrait(cls: Symbol)(using Context): Boolean =
            """ Is this a Java static accessed from trait `cls`, which is not a subclass on the JVM?"""
            isTerm and owner.isJavaStaticsClass and cls.`is`(Trait)

        def isCoDefinedWith(other: Symbol)(using Context): Boolean =  # check if they are defined in the same file(or a jar)
            """ Is this denotation defined in the same scope and compilation unit as that symbol?"""
            (self.effectiveOwner == other.effectiveOwner) and:
                not self.effectiveOwner.`is`(PackageClass) or self.isAbsent(canForce = False) or other.isAbsent(canForce = False) or:
                    thisFile = self.symbol.associatedFile
                    thatFile = other.associatedFile
                    (thisFile == None or thatFile == None or thisFile == thatFile)

        def isCoDefinedGiven(cls: Symbol)(using Context): Boolean =  # previous scheme used in 3.0  # new scheme from 3.1
            """ Do this symbol and `cls` represent a pair of a given or implicit method and
                its associated class that were defined by a single definition?
                This can mean one of two things:
                 - the method and class are defined in a structural given instance, or
                 - the class is an implicit class and the method is its implicit conversion.
            """
            `is`(Method) and isOneOf(GivenOrImplicit) and (`is`(Synthetic) or cls.isOneOf(GivenOrImplicit)) and name == cls.name.toTermName
            and owner == cls.owner

        def isStableMember(using Context): Boolean =
            """ Is this a denotation of a stable term (or an arbitrary type)?
               Terms are stable if they are idempotent (as in TreeInfo.Idempotent): that is, they always return the same value,
               if any.

               A *member* is stable, basically, if it behaves like a field projection: that is, it projects a constant result
               out of its owner.

               However, a stable member might not yet be initialized (if it is an object or anyhow lazy).
               So the first call to a stable member might fail and/or produce side effects.

               Note, (f: => T) is treated as a stable TermRef only in Capture Sets.
            """
            def isUnstableValue =
                isOneOf(UnstableValueFlags) or info.isInstanceOf[ExprType] or isAllOf(InlineParam)

            isType or `is`(StableRealizable) or exists and not isUnstableValue

        open def isNoInitsRealClass(using Context): Boolean =
            """ Is this a denotation of a real class that does not have - either direct or inherited -
                initialization code?
            """
            isRealClass and (asClass.baseClasses.forall(_.`is`(NoInits)) or defn.isAssuredNoInits(symbol))

        def isRealMethod(using Context): Boolean =
            """ Is this a "real" method? A real method is a method which is:
                - not an accessor
                - not an anonymous function
            """
            self.`is`(Method, butNot = Accessor) and not isAnonymousFunction

        def isMutableVar(using Context): Boolean = `is`(Mutable, butNot = Method)
        """ A mutable variable (not a getter or setter for it)"""

        def isMutableVarOrAccessor(using Context): Boolean =
            """ A mutable variable or its getter or setter"""
            `is`(Mutable) and (not `is`(Method) or `is`(Accessor))

        def isGetter(using Context): Boolean =
            """ Is this a getter?"""
            self.`is`(Accessor) and not originalName.isSetterName
            and not (originalName.isScala2LocalSuffix and symbol.owner.`is`(Scala2x))

        def isSetter(using Context): Boolean =
            """ Is this a setter?"""
            self.`is`(Accessor) and originalName.isSetterName
            and (not isCompleted or info.firstParamTypes.nonEmpty)
        # to avoid being fooled by   var x_= : Unit = ...

        def isImport: Boolean = name == nme.IMPORT
        """ Is this a symbol representing an import?"""

        def isClassConstructor: Boolean = name == nme.CONSTRUCTOR
        """ Is this the constructor of a class?"""

        def isConstructor: Boolean = name.isConstructorName
        """ Is this the constructor of a trait or a class"""

        def isLocalDummy: Boolean = name.isLocalDummyName
        """ Is this a local template dummmy?"""

        def isPrimaryConstructor(using Context): Boolean =
            """ Does this symbol denote the primary constructor of its enclosing class?"""
            isConstructor and owner.primaryConstructor == symbol

        open def isSecondaryConstructor(using Context): Boolean =
            """ Does this symbol denote a secondary constructor for its enclosing class?"""
            isConstructor and owner.primaryConstructor != symbol

        def isStaticConstructor(using Context): Boolean =
            """ Does this symbol denote the static constructor of its enclosing class?"""
            name.isStaticConstructorName

        open def isSubClass(base: Symbol)(using Context): Boolean = False
        """ Is this a subclass of the given class `base`?"""

        open def derivesFrom(base: Symbol)(using Context): Boolean = False
        """ Is this a subclass of `base`,
            and is the denoting symbol also different from `Null` or `Nothing`?
            @note  erroneous classes are assumed to derive from all other classes
                   and all classes derive from them.
            @note may return a false negative when `this.info.isInstanceOf[TempClassInfo]`.
        """

        def mayDeriveFrom(base: Symbol)(using Context): Boolean =
            """ Could `this` derive from `base` now or in the future.
                For consistency with derivesFrom, the info is only forced when this is a ClassDenotation.
                If the info is a TempClassInfo then the baseClassSet may be temporarily approximated as empty.
                This is problematic when stability of `!derivesFrom(base)` is assumed for soundness,
                e.g., in `TypeComparer#provablyDisjointClasses`.
                @note may return a false positive when `this.info.isInstanceOf[TempClassInfo]`.
            """
            self.isInstanceOf[ClassDenotation] and (info.isInstanceOf[TempClassInfo] or derivesFrom(base))

        def derivesFrom(base: Symbol, defaultIfUnknown: Boolean)(using Context): Boolean =
            if defaultIfUnknown #[== true]#: mayDeriveFrom(base) else: derivesFrom(base)

        open def isAnnotation(using Context): Boolean =
            """ Is this a Scala or Java annotation ?"""
            isClass and (derivesFrom(defn.AnnotationClass) or `is`(JavaAnnotation))

        open def isSerializable(using Context): Boolean =
            """ Is this symbol a class that extends `java.io.Serializable` ?"""
            isClass and derivesFrom(defn.JavaSerializableClass)

        open def isValueClass(using Context): Boolean = False
        """ Is this symbol a class that extends `AnyVal`? Overridden in ClassDenotation"""

        def isNullableClass(using Context): Boolean =
            """ Is this symbol a class of which `null` is a value?"""
            if ctx.mode.`is`(Mode.SafeNulls) and not ctx.phase.erasedTypes:
                symbol == defn.NullClass or symbol == defn.AnyClass or symbol == defn.AnyValClass
                or symbol == defn.MatchableClass
            else: isNullableClassAfterErasure

        def isNullableClassAfterErasure(using Context): Boolean =
            """ Is this symbol a class of which `null` is a value after erasure?
                For example, if `-Yexplicit-nulls` is set, `String` is not nullable before erasure,
                but it becomes nullable after erasure.
            """
            # `Null` derives from `AnyVal` under explicit nulls, so it would be excluded by
            # `!isValueClass`, even though `null` is of course a value of it.
            isClass
            and (if isValueClass: symbol == defn.NullClass or ctx.explicitNulls and symbol == defn.AnyValClass else: not `is`(ModuleClass) and symbol != defn.NothingClass)

        open def isAccessPrivilegedThisType(pre: Type)(using Context): Boolean =
            """ Is `pre` the same as C.this, where C is exactly the owner of this symbol,
                or, if this symbol is protected, a subclass of the owner?
            """
            match pre:
            case (pre: ThisType): (pre.cls `eq` owner) or self.`is`(Protected) and pre.cls.derivesFrom(owner)
            case (pre: TermRef): pre.symbol.moduleClass == owner
            case _: False

        def isAccessibleFrom(pre: Type, superAccess: Boolean = False)(using Context): Boolean =
            """ Is this definition accessible as a member of tree with type `pre`?
                @param pre          The type of the tree from which the selection is made
                @param superAccess  Access is via super
                Everything is accessible if `pre` is `NoPrefix`.
                A symbol with type `NoType` is not accessible for any other prefix.

                As a side effect, drop Local flags of members that are not accessed via the ThisType
                of their owner.
            """
            def accessWithin(boundary: Symbol) =
                """ Are we inside definition of `boundary`?
                    If this symbol is Java defined, package structure is interpreted to be flat.
                """
                ctx.owner.isContainedIn(boundary)
                and not (`is`(JavaDefined) and boundary.`is`(PackageClass) and ctx.owner.enclosingPackageClass != boundary)

            def accessWithinLinked(boundary: Symbol) =
                """ Are we within definition of linked class of `boundary`?"""
                linked = boundary.linkedClass
                (linked `ne` NoSymbol) and accessWithin(linked)

            def isProtectedAccessOK: Boolean =
                """ Is protected access to target symbol permitted?"""
                cls = protectedOwner.enclosingSubClass
                if not cls.exists: pre.termSymbol.isPackageObject and accessWithin(pre.termSymbol.owner)
                else if isJavaStaticAccessedInTrait(cls): False
                else:
                    def isConstructorAccessOK = isConstructor and ctx.isSuperCallContext
                    # allow accesses to types from arbitrary subclasses fixes #4737
                    # don't perform this check for static members
                    isType or pre.derivesFrom(cls) or isConstructorAccessOK or owner.`is`(ModuleClass)

            if pre `eq` NoPrefix: True
            else if isAbsent(): False
            else:
                boundary = accessBoundary(owner)
                boundary.isTerm or boundary.isRoot or (accessWithin(boundary) or accessWithinLinked(boundary)) and:
                    not self.`is`(Local) or isAccessPrivilegedThisType(pre) or canBeLocal(name, flags) and:
                        resetFlag(Local)
                        True
                or self.`is`(Protected) and (superAccess or pre.isInstanceOf[ThisType] or ctx.phase.erasedTypes or isProtectedAccessOK)

        open def membersNeedAsSeenFrom(pre: Type)(using Context): Boolean =
            """ Do members of this symbol need translation via asSeenFrom when
                accessed via prefix `pre`?
            """
            def preIsThis =
                match pre:
                case (pre: ThisType): pre.sameThis(thisType)
                case _: False

            not (self.isTerm or self.isStaticOwner and not self.seesOpaques or ctx.erasedTypes or (pre `eq` NoPrefix) or preIsThis)

        open def isAsConcrete(that: Symbol)(using Context): Boolean =
            """ Is this symbol concrete, or that symbol deferred?"""
            not self.`is`(Deferred) or that.`is`(Deferred)

        open def hasDefaultParams(using Context): Boolean =
            """ Does this symbol have defined or inherited default parameters?
                Default parameters are recognized until erasure.
            """
            if ctx.erasedTypes: False
            else if `is`(HasDefaultParams): True
            else if `is`(NoDefaultParams) or not `is`(Method): False
            else:
                result =
                    rawParamss.nestedExists(_.`is`(HasDefault)) or allOverriddenSymbols.exists(_.hasDefaultParams)

                setFlag(if result: HasDefaultParams else: NoDefaultParams)
                result

        open def isStrictValDef(using Context): Boolean =
            """ Symbol is a non-lazy value definition"""
            isTerm and not isOneOf(MethodOrLazy) and not isLocalDummy

        open def isWeakOwner(using Context): Boolean =
            """ Symbol is an owner that would be skipped by effectiveOwner. Skipped are
                 - package objects
                 - non-lazy valdefs
            """
            isPackageObject or isStrictValDef

        open def isSkolem: Boolean = name == nme.SKOLEM

        # Java language spec: https://docs.oracle.com/javase/specs/jls/se11/html/jls-15.html#jls-15.12.3
        # Scala 2 spec: https://scala-lang.org/files/archive/spec/2.13/06-expressions.html#signature-polymorphic-methods
        open def isSignaturePolymorphic(using Context): Boolean =
            containsSignaturePolymorphic and `is`(JavaDefined) and hasAnnotation(defn.NativeAnnot) and atPhase(typerPhase)(symbol.denot).paramSymss.matchWith:
                case List(List(p)): p.info.isRepeatedParam
                case _: False

        open def containsSignaturePolymorphic(using Context): Boolean =
            maybeOwner == defn.MethodHandleClass or maybeOwner == defn.VarHandleClass

        open def originalSignaturePolymorphic(using Context): Denotation =
            if containsSignaturePolymorphic and not isSignaturePolymorphic:
                d = owner.info.member(name)
                if d.symbol.isSignaturePolymorphic: d else: NoDenotation
            else: NoDenotation

        open def isInlineMethod(using Context): Boolean = isAllOf(InlineMethod, butNot = Accessor)
        open def isInlineTrait(using Context): Boolean = isAllOf(InlineTrait)
        open def isSpecializedMethod(using Context): Boolean = Specialization.isSpecializedMethod(symbol)
        open def isSpecializedTrait(using Context): Boolean = Specialization.isSpecializedTrait(symbol)

        open def isRetainedInline(using Context): Boolean =
            """ Does this method or field need to be retained at runtime"""
            `is`(Inline, butNot = Deferred) and allOverriddenSymbols.exists(not _.`is`(Inline))

        open def isRetainedInlineMethod(using Context): Boolean =
            """ Does this method need to be retained at runtime"""
            `is`(Method, butNot = Accessor) and isRetainedInline

        def isScala2Macro(using Context): Boolean =
            """ Is this a Scala 2 macro"""
            isScala2MacroInScala3 or (`is`(Macro) and symbol.owner.`is`(Scala2x))

        # Consider the macros of StringContext as plain Scala 2 macros when
        # compiling the standard library with Dotty.
        # This should be removed on Scala 3.x
        def isScala2MacroInScala3(using Context): Boolean =  # flag is set initially for macros - we check if it's a scala 2 macro before completing the type constructor so do not force the info to check the flag
            """ Is this a Scala 2 macro defined"""
            `is`(Macro, butNot = Inline) and flagsUNSAFE.`is`(Erased) and owner.ne(defn.StringContextClass)

        open def isErased(using Context): Boolean =
            """ An erased value or an erased inline method or field"""
            `is`(Erased) or defn.erasedValueMethods.contains(symbol)

        open def isEffectivelyErased(using Context): Boolean =
            """ An erased value, a phantom symbol or an erased inline method or field"""
            isErased or `is`(PhantomSymbol)
            or `is`(Inline) and not isRetainedInline and not hasAnnotation(defn.ScalaStaticAnnot)

        open def hasPublicInBinary(using Context): Boolean =
            """ Is this a member that will become public in the generated binary"""
            isTerm and hasAnnotation(defn.PublicInBinaryAnnot)

        open def matchNullaryLoosely(using Context): Boolean =
            """ ()T and => T types should be treated as equivalent for this symbol.
                Note: For the moment, we treat Scala-2 compiled symbols as loose matching,
                because the Scala library does not always follow the right conventions.
                Examples are: isWhole(), toInt(), toDouble() in BigDecimal, Numeric, RichInt, ScalaNumberProxy.
            """
            def test(sym: Symbol) =
                sym.`is`(JavaDefined) or sym.owner == defn.AnyClass or sym == defn.Object_clone
                or sym.owner.`is`(Scala2x)

            self.exists and (test(symbol) or allOverriddenSymbols.exists(test))

        # ------ access to related symbols ---------------------------------

        #[ Modules and module classes are represented as follows:
         *
         * object X extends Y { def f() }
         *
         * <module> lazy val X: X$ = new X$
         * <module> class X$ extends Y { this: X.type => def f() }
         *
         * During completion, references to moduleClass and sourceModules are stored in
         * the completers.
        ]#

        def moduleClass(using Context): Symbol =
            """ If this a module, return the corresponding class, if this is a module, return itself,
                otherwise NoSymbol
            """
            def notFound =
                if (Config.showCompletions): println(s"missing module class for {name}: {myInfo}")
                NoSymbol

            if self.`is`(ModuleVal):
                match myInfo.stripAnnots:
                case (info: TypeRef): info.symbol
                case ExprType(info: TypeRef): info.symbol  # needed after uncurry, when module terms might be accessor defs
                case (info: LazyType): info.moduleClass
                case (t: MethodType):
                    match t.resultType:
                    case (info: TypeRef): info.symbol
                    case _: notFound
                case _: notFound
            else if self.`is`(ModuleClass): symbol
            else: NoSymbol

        def sourceModule(using Context): Symbol =
            """ If this a module class, return the corresponding module, if this is a module, return itself,
                otherwise NoSymbol
            """
            if (self.`is`(ModuleClass)):
                match myInfo:
                case ClassInfo(_, _, _, _, selfType):
                    def sourceOfSelf(tp: TypeOrSymbol): Symbol =
                        match (tp: @unchecked):
                        case (tp: TermRef): tp.symbol
                        case (tp: Symbol): sourceOfSelf(tp.info)
                        case (tp: RefinedType): sourceOfSelf(tp.parent)
                        case (tp: AnnotatedType): sourceOfSelf(tp.parent)
                        case (tp: ThisType): tp.cls

                    sourceOfSelf(selfType)
                case (info: LazyType): info.sourceModule
                case _: NoSymbol
            else if (self.`is`(ModuleVal)): symbol
            else: NoSymbol

        open def accessedFieldOrGetter(using Context): Symbol =
            """ The field accessed by this getter or setter, or if it does not exist, the getter"""
            fieldName = if (isSetter): name.asTermName.getterName else: name
            d = owner.info.decl(fieldName)
            field = d.suchThat(not _.`is`(Method)).symbol
            def getter = d.suchThat(_.info.isParameterless).symbol
            field `orElse` getter

        open def underlyingSymbol(using Context): Symbol =
            """ The field accessed by a getter or setter, or
                if it does not exists, the getter of a setter, or
                if that does not exist the symbol itself.
            """
            if (`is`(Accessor)): accessedFieldOrGetter `orElse` symbol else: symbol

        def ownersIterator(using Context): Iterator[Symbol] =
            """ The chain of owners of this denotation, starting with the denoting symbol itself"""
            new Iterator[Symbol]:
                private var current := symbol
                def hasNext = current.exists

                def next(): Symbol =
                    result = current
                    current := current.owner
                    result

        def skipWeakOwner(using Context): Symbol =
            """ The closest enclosing symbol that is not a weak owner"""
            if isWeakOwner: owner.skipWeakOwner else: symbol

        def effectiveOwner(using Context): Symbol = owner.skipWeakOwner
        """ The closest properly enclosing symbol that is not a weak owner"""

        def skipStrictValDef(using Context): Symbol =
            """ The closest enclosing symbol that is not a strict value definition"""
            if isStrictValDef: owner.skipStrictValDef else: symbol

        def skipLocalDummy(using Context): Symbol = if isLocalDummy: owner else: symbol

        def enclosingClass(using Context): Symbol =
            """ The class containing this denotation.
                If this denotation is already a class, return itself
                Definitions flagged with JavaStatic are treated specially.
                Their enclosing class is not the lexically enclosing class,
                but in turn the enclosing class of the latter. This reflects
                the context created by `Context#superCallContext`, `Context#thisCallArgContext`
                for these definitions.

                Note, that as packages have ClassSymbols, top level classes will have an `enclosingClass`
                with Package flag set.
            """
            def enclClass(sym: Symbol, skip: Boolean): Symbol =
                def newSkip = sym.`is`(JavaStaticTerm)
                if not sym.exists: NoSymbol
                else if sym.isClass: if skip or sym.isRefinementClass: enclClass(sym.owner, newSkip) else: sym
                else: enclClass(sym.owner, skip or newSkip)

            enclClass(symbol, False)

        open def skipLocalOwners(using Context): Symbol =
            """ Skips symbol that are not owned by a class"""
            if symbol.owner.isClass: symbol else: symbol.owner.skipLocalOwners

        def lexicallyEnclosingClass(using Context): Symbol =
            """ A class that in source code would be lexically enclosing"""
            if (not exists or isClass): symbol else: owner.lexicallyEnclosingClass

        def isExtensibleClass(using Context): Boolean =
            """ A class is extensible if it is not final, nor a module class,
                nor an anonymous class.
            """
            isClass and not isOneOf(FinalOrModuleClass) and not isAnonymousClass

        def isEffectivelyFinal(using Context): Boolean =
            """ A symbol is effectively final if it cannot be overridden"""
            isOneOf(EffectivelyFinalFlags) or `is`(Inline, butNot = Deferred) or `is`(JavaDefinedVal, butNot = Method) or isConstructor
            or exists and not owner.isExtensibleClass and not `is`(Deferred)

        # Deferred symbols can arise through parent refinements under x.modularity.
        # For them, the overriding relationship reverses anyway, so
        # being in a final class does not mean the symbol cannot be
        # implemented concretely in a superclass.

        def isEffectivelySealed(using Context): Boolean =
            """ A class is effectively sealed if has the `final` or `sealed` modifier, or it
                is defined in Scala 3 and is neither abstract nor open.
                A member of a Magic class is effectively sealed if it is a concrete term member
                that is not declared open.
            """
            isOneOf(FinalOrSealed) or isClass and (not isOneOf(EffectivelyOpenFlags) or isLocalToCompilationUnit)
            or isTerm and not isOneOf(DeferredOrOpen) and owner.`is`(Magic)

        def isLocalToCompilationUnit(using Context): Boolean =
            """ Is symbol visible only in the current compilation unit?"""
            `is`(Private) or owner.isTerm or privateWithin.exists and not privateWithin.`is`(Package)
            or not owner.`is`(Package) and owner.isLocalToCompilationUnit

        def isTransparentClass(using Context): Boolean =
            `is`(TransparentType) or defn.isAssumedTransparent(symbol)

        def enclosingClassNamed(name: Name)(using Context): Symbol =
            """ The class containing this denotation which has the given effective name."""
            cls = enclosingClass
            if (cls.effectiveName == name or not cls.exists): cls else: cls.owner.enclosingClassNamed(name)

        def enclosingMethod(using Context): Symbol =
            """ The closest enclosing method containing this definition.
                A local dummy owner is mapped to the primary constructor of the class.
            """
            if (self.`is`(Method)): symbol
            else if (self.isClass): primaryConstructor
            else if (self.exists): owner.enclosingMethod
            else: NoSymbol

        def enclosingMethodOrStatic(using Context): Symbol =
            """ The closest enclosing method or static symbol containing this definition.
                A local dummy owner is mapped to the primary constructor of the class.
            """
            if self.`is`(Method) or self.hasAnnotation(defn.ScalaStaticAnnot): symbol
            else if self.isClass: primaryConstructor
            else if self.exists: owner.enclosingMethodOrStatic
            else: NoSymbol

        def enclosingExtensionMethod(using Context): Symbol =
            """ The closest enclosing extension method containing this definition,
                including methods outside the current class.
            """
            if self.`is`(ExtensionMethod): symbol
            else if self.exists: owner.enclosingExtensionMethod
            else: NoSymbol

        def topLevelClass(using Context): Symbol =
            """ The top-level class containing this denotation,
                except for a toplevel module, where its module class is returned.
            """
            @tailrec def topLevel(d: SymDenotation): Symbol =
                if (d.isTopLevelClass): d.symbol else: topLevel(d.owner)

            sym = topLevel(self)
            if (sym.isClass): sym else: sym.moduleClass

        def isTopLevelClass(using Context): Boolean =
            not self.exists or self.isEffectiveRoot or self.`is`(PackageClass) or self.owner.`is`(PackageClass)

        def enclosingPackageClass(using Context): Symbol =
            """ The package class containing this denotation"""
            if (self.`is`(PackageClass)): symbol else: owner.enclosingPackageClass

        open def registerCompanion(target: Symbol)(using Context) = ()
        """ Register target as a companion; overridden in ClassDenotation"""

        open def registeredCompanion(using Context): Symbol = NoSymbol
        """ The registered companion; overridden in ClassDenotation"""

        open def registeredCompanion_=(c: Symbol): Unit = ()

        def companionModule(using Context): Symbol =
            """ The module object with the same (term-) name as this class or module class,
                and which is also defined in the same scope and compilation unit.
                NoSymbol if this module does not exist.
            """
            if (`is`(Module)): sourceModule
            else if registeredCompanion.isAbsent(): NoSymbol
            else: registeredCompanion.sourceModule

        private def companionType(using Context): Symbol =
            if (`is`(Package)): NoSymbol
            else if (`is`(ModuleVal)): moduleClass.denot.companionType
            else if registeredCompanion.isAbsent(): NoSymbol
            else: registeredCompanion

        def companionClass(using Context): Symbol =
            """ The class with the same (type-) name as this module or module class,
                and which is also defined in the same scope and compilation unit.
                NoSymbol if this class does not exist.
            """
            companionType.suchThat(_.isClass).symbol

        def scalacLinkedClass(using Context): Symbol =
            if (self.`is`(ModuleClass)): companionNamed(effectiveName.toTypeName)
            else if (self.isClass): companionNamed(effectiveName.moduleClassName)
            else: NoSymbol

        private def companionNamed(name: TypeName)(using Context): Symbol =
            """ Find companion class symbol with given name, or NoSymbol if none exists.
                Three alternative strategies:
                1. If owner is a class, look in its members, otherwise
                2. If current compilation unit has a typed tree,
                   determine the defining statement sequence and search its trees, otherwise
                3. If context has an enclosing scope which defines this symbol,
                   lookup its companion in the same scope.
            """
            unit = ctx.compilationUnit
            if (owner.isClass): owner.unforcedDecls.lookup(name).suchThat(_.isCoDefinedWith(symbol)).symbol
            else if (not owner.exists or (unit `eq` NoCompilationUnit)): NoSymbol
            else if (not unit.tpdTree.isEmpty):
                tpd.definingStats(symbol).iterator.map(tpd.definedSym).find(_.name == name).getOrElse(NoSymbol)
            else if (ctx.scope `eq` EmptyScope): NoSymbol
            else if (ctx.scope.lookup(self.name) == symbol): ctx.scope.lookup(name)
            else: companionNamed(name)(using ctx.outersIterator.dropWhile(_.scope `eq` ctx.scope).next())

        def isLinkedWith(sym: Symbol)(using Context): Boolean =
            """ Is this symbol the same or a linked class of `sym`?"""
            (symbol `eq` sym) or (linkedClass `eq` sym)

        def linkedClass(using Context): Symbol =
            """ If this is a class, the module class of its companion object.
                If this is a module class, its companion class.
                NoSymbol otherwise.
            """
            if (self.`is`(ModuleClass)): companionClass
            else if (self.isClass): companionModule.moduleClass
            else: NoSymbol

        def enclosingSubClass(using Context): Symbol =
            """ The class that encloses the owner of the current context
                and that is a subclass of this class. NoSymbol if no such class exists.
                Java statics are entered in a companion module, but in Java they are part
                of the class body (JLS 8.1.6), where protected access is allowed (JLS 6.6.2.1).
                So the companion class of a Java statics module is also considered.
            """
            ctx.owner.ownersIterator.flatMap(owner => if owner.isJavaStaticsClass: Iterator(owner, owner.companionClass) else: Iterator.single(owner)).findSymbol:
                _.isSubClass(symbol)

        open def opaqueAlias(using Context): Type =
            """ The alias of an opaque type alias that's stored in the self type of the
                containing object.
            """
            def recur(tp: Type): Type =
                match tp.stripAnnots:
                case RefinedType(parent, rname, TypeAlias(alias)):
                    if rname == name: alias.stripLazyRef else: recur(parent)
                case _: NoType

            recur(owner.asClass.givenSelfType)

        def matchingDecl(inClass: Symbol, site: Type, name: Name = self.name)(using Context): Symbol =
            """ The non-private symbol whose name and type matches the type of this symbol
                in the given class.
                @param inClass   The class containing the result symbol's definition
                @param site      The base type from which member types are computed

                inClass <-- find denot.symbol      class C { <-- symbol is here }

                                 site: Subtype of both inClass and C
            """
            var denot := inClass.info.nonPrivateDecl(name)
            if (denot.isTerm):
                #[ types of the same name always match ]# denot := denot.matchingDenotation(site, site.memberInfo(symbol), symbol.targetName)
            denot.symbol

        def matchingMember(site: Type)(using Context): Symbol =
            """ The non-private member of `site` whose name and type matches the type of this symbol"""
            var denot := site.nonPrivateMember(name)
            if (denot.isTerm):
                #[ types of the same name always match ]# denot := denot.matchingDenotation(site, site.memberInfo(symbol), symbol.targetName)
            denot.symbol

        def canMatchInheritedSymbols(using Context): Boolean =
            """ If false, this symbol cannot possibly participate in an override,
                either as overrider or overridee.
            """
            maybeOwner.isClass and memberCanMatchInheritedSymbols

        def memberCanMatchInheritedSymbols(using Context): Boolean =
            """ If false, this class member cannot possibly participate in an override,
                either as overrider or overridee.
            """
            not isConstructor and not `is`(Private)

        def overriddenSymbol(inClass: ClassSymbol, siteClass: ClassSymbol = owner.asClass)(using Context): Symbol =
            """ The symbol, in class `inClass`, that is overridden by this denotation in class `siteClass`."""
            if (not canMatchInheritedSymbols and (owner `ne` inClass)): NoSymbol
            else: matchingDecl(inClass, siteClass.thisType)

        def allOverriddenSymbols(using Context): Iterator[Symbol] =
            """ All symbols overridden by this denotation."""
            if (not canMatchInheritedSymbols): Iterator.empty else: overriddenFromType(owner.info)

        def nextOverriddenSymbol(using Context): Symbol =
            """ Equivalent to `allOverriddenSymbols.headOption.getOrElse(NoSymbol)` but more efficient."""
            overridden = allOverriddenSymbols
            if (overridden.hasNext): overridden.next() else: NoSymbol

        def extendedOverriddenSymbols(using Context): Iterator[Symbol] =
            """ Returns all matching symbols defined in parents of the selftype."""
            if (not canMatchInheritedSymbols): Iterator.empty
            else: overriddenFromType(owner.asClass.classInfo.selfType)

        private def overriddenFromType(tp: Type)(using Context): Iterator[Symbol] =
            match tp.baseClasses:
            case _ :: inherited: inherited.iterator.map(overriddenSymbol(_)).filter(_.exists)
            case Nil: Iterator.empty

        def overridingSymbol(inClass: ClassSymbol)(using Context): Symbol =
            """ The symbol overriding this symbol in given subclass `inClass`.

                @pre `inClass` is a subclass of this symbol's owner
            """
            if (canMatchInheritedSymbols): matchingDecl(inClass, inClass.thisType) else: NoSymbol

        def superSymbolIn(base: Symbol)(using Context): Symbol =
            """ The symbol accessed by a super in the definition of this symbol when
                seen from class `base`. This symbol is always concrete.
                pre: `this.owner` is in the base class sequence of `base`.
            """
            @tailrec def loop(bcs: List[ClassSymbol]): Symbol =
                match bcs:
                case bc :: bcs1:
                    sym = matchingDecl(bcs.head, base.thisType).suchThat(alt => not alt.`is`(Deferred)).symbol
                    if (sym.exists): sym else: loop(bcs.tail)
                case _: NoSymbol

            loop(base.info.baseClasses.dropWhile(owner != _).tail)

        @tailrec def isIncompleteIn(base: Symbol)(using Context): Boolean =
            """ A member of class `base` is incomplete if
                (1) it is declared deferred or
                (2) it is abstract override and its super symbol in `base` is
                    nonexistent or incomplete.
            """
            self.`is`(Deferred) or self.`is`(AbsOverride) and:
                supersym = superSymbolIn(base)
                supersym == NoSymbol or supersym.denot.isIncompleteIn(base)

        def accessBoundary(base: Symbol)(using Context): Symbol =
            """ The class or term symbol up to which this symbol is accessible,
                or RootClass if it is public.
                @param base  The access boundary to assume if this symbol is protected
            """
            if (self.`is`(Private)): owner
            else if (privateWithin.exists and (not ctx.phase.erasedTypes or self.`is`(JavaDefined))):
                privateWithin
            else if (self.`is`(Protected)): base
            else: defn.RootClass

        def isPublic(using Context): Boolean = accessBoundary(owner) == defn.RootClass

        open def primaryConstructor(using Context): Symbol = NoSymbol
        """ The primary constructor of a class or trait, NoSymbol if not applicable."""

        open def currentSymbol(using Context): Symbol =
            """ The current declaration in this symbol's class owner that has the same name
                as this one, and, if there are several, also has the same signature.
            """
            candidates = owner.info.decls.lookupAll(name)

            def test(sym: Symbol): Symbol =
                if (sym == symbol or sym.signature == signature): sym
                else if (candidates.hasNext): test(candidates.next())
                else: NoSymbol

            if (candidates.hasNext):
                sym = candidates.next()
                if (candidates.hasNext): test(sym) else: sym
            else: NoSymbol

        # ----- type-related ------------------------------------------------

        open def typeParams(using Context): List[TypeSymbol] = Nil
        """ The type parameters of a class symbol, Nil for all other symbols"""

        open def thisType(using Context): Type = NoPrefix
        """ The type This(cls), where cls is this class, NoPrefix for all other symbols"""

        open def typeRef(using Context): TypeRef = TypeRef(maybeOwner.thisType, symbol)
        open def termRef(using Context): TermRef = TermRef(maybeOwner.thisType, symbol)

        open def appliedRef(using Context): Type =
            """ The typeRef applied to its own type parameters"""
            typeRef.appliedTo(symbol.typeParams.map(_.typeRef))

        open def namedType(using Context): NamedType =
            """ The NamedType representing this denotation at its original location.
                Same as either `typeRef` or `termRef` depending whether this denotes a type or not.
            """
            if (isType): typeRef else: termRef

        open def javaTypeRef(using Context) =
            """ Like typeRef, but the prefix is widened.

                See tests/neg/i19619/Test.scala
            """
            TypeRef(maybeOwner.reachablePrefix.widen, symbol)

        open def reachableTypeRef(using Context) =
            """ Like typeRef, but objects in the prefix are represented by their singleton type,
                this means we output `pre.O.member` rather than `pre.O$.this.member`.

                This is required to avoid owner crash in ExplicitOuter.
                See tests/pos/i10769.scala
            """
            TypeRef(owner.reachablePrefix, symbol)

        open def reachableRawTypeRef(using Context) =
            """ The reachable typeRef with wildcard arguments for each type parameter"""
            reachableTypeRef.appliedTo(typeParams.map(_ => TypeBounds.emptyPolyKind))

        open def reachableTermRef(using Context): Type =
            """ Like termRef, if it is addressable from the current context,
                but objects in the prefix are represented by their singleton type,
                this means we output `pre.O.member` rather than `pre.O$.this.member`.

                This is required to avoid owner crash in ExplicitOuter.
                See tests/pos/i10769.scala

                If the reference is to an object that is not accessible from the
                current context since the object is nested in a class that is not an outer
                class of the current context, fall back to a TypeRef to the module class.
                Test case is tests/pos/i17556.scala.
                If the reference is to some other inaccessible object, throw an AssertionError.
            """
            match owner.reachablePrefix:
            case (pre: SingletonType): TermRef(pre, symbol)
            case pre if symbol.`is`(ModuleVal): TypeRef(pre, symbol.moduleClass)
            case _: raise AssertionError(i"cannot compute path to TermRef {self} from {ctx.owner}")

        open def reachableThisType(using Context): Type =
            """ Like thisType, but objects in the type are represented by their singleton type,
                this means we output `pre.O.member` rather than `pre.O$.this.member`.
            """
            if self.`is`(Package): symbol.thisType
            else if self.isTerm: NoPrefix
            else if self.`is`(Module): TermRef(owner.reachableThisType, self.sourceModule)
            else: ThisType.raw(TypeRef(owner.reachableThisType, symbol.asType))

        open def reachablePrefix(using Context): Type =
            """ Like `reachableThisType`, except if that would refer to a class where
                the `this` cannot be accessed. In that case, fall back to the
                rawTypeRef of the class. E.g. instead of `A.this.X` where `A.this`
                is inaccessible, use `A#X`.
            """
            match reachableThisType:
            case (pre: ThisType) if not pre.cls.isStaticOwner and not ctx.owner.isContainedIn(pre.cls):
                pre.cls.reachableRawTypeRef
            case pre: pre

        def variance(using Context): Variance =
            """ The variance of this type parameter or type member as a subset of
                {Covariant, Contravariant}
            """
            if `is`(Covariant): Covariant
            else if `is`(Contravariant): Contravariant
            else: EmptyFlags

        open def typeParamCreationFlags: FlagSet = TypeParam
        """ The flags to be used for a type parameter owned by this symbol.
            Overridden by ClassDenotation.
        """

        open def kindString: String =
            if myFlags.`is`(ModuleClass): "module class"
            else if myFlags.`is`(Trait): "trait"
            else if isClass: "class"
            else if isType: "type"
            else if myFlags.`is`(Module): "object"
            else if myFlags.`is`(Method): "method"
            else: "val"

        override open def toString: String = s"{kindString} {name}"
        # ----- Sanity checks and debugging */

        open def debugString: String = toString + "#" + symbol.id  # !!! DEBUG

        open def hasSkolems(tp: Type): Boolean =
            match tp:
            case (tp: SkolemType): True
            case (tp: NamedType): hasSkolems(tp.prefix)
            case (tp: RefinedType): hasSkolems(tp.parent) or hasSkolems(tp.refinedInfo)
            case (tp: RecType): hasSkolems(tp.parent)
            case (tp: TypeBounds): hasSkolems(tp.lo) or hasSkolems(tp.hi)
            case (tp: TypeVar): hasSkolems(tp.permanentInst)
            case (tp: ExprType): hasSkolems(tp.resType)
            case (tp: AppliedType): hasSkolems(tp.tycon) or tp.args.exists(hasSkolems)
            case (tp: LambdaType): tp.paramInfos.exists(hasSkolems) or hasSkolems(tp.resType)
            case (tp: AndOrType): hasSkolems(tp.tp1) or hasSkolems(tp.tp2)
            case (tp: AnnotatedType): hasSkolems(tp.parent)
            case _: False

        open def assertNoSkolems(tp: Type): Unit =
            if (not self.isSkolem):
                assert(not hasSkolems(tp), s"assigning type {tp} containing skolems to {self}")

        # ----- copies and transforms  ----------------------------------------

        #[protected]# open def newLikeThis(s: Symbol, i: Type, pre: Type, isRefinedMethod: Boolean)(using Context): SingleDenotation =
            if isRefinedMethod: new JointRefDenotation(s, i, currentStablePeriod, pre, isRefinedMethod)
            else: new UniqueRefDenotation(s, i, currentStablePeriod, pre)

        def copySymDenotation(symbol: Symbol = self.symbol, owner: Symbol = self.owner, name: Name = self.name, initFlags: FlagSet = UndefinedFlags, info: Type | Null = None, privateWithin: Symbol | Null = None, annotations: List[Annotation] | Null = None, rawParamss: List[List[Symbol]] | Null = None)(using Context): SymDenotation =
            """ Copy this denotation, overriding selective fields"""
            # simulate default parameters, while also passing implicit context ctx to the default values
            initFlags1 = (if (initFlags != UndefinedFlags): initFlags else: self.flags)
            info1 = if (info != None): info else: self.info
            if (ctx.isAfterTyper and changedClassParents(info, info1, completersMatter = False)):
                assert(
                    ctx.phase.changesParents,
                    i"undeclared parent change at {ctx.phase} for {self}, was: {info}, now: {info1}"
                )
            privateWithin1 = if (privateWithin != None): privateWithin else: self.privateWithin
            annotations1 = if (annotations != None): annotations else: self.annotations
            rawParamss1 = if rawParamss != None: rawParamss else: self.rawParamss
            d = SymDenotation(symbol, owner, name, initFlags1, info1, privateWithin1)
            d.annotations := annotations1
            d.rawParamss := rawParamss1
            d.registeredCompanion := registeredCompanion
            d

        open def copyCaches(`from`: SymDenotation, phase: Phase)(using Context): {self} = self
        """ Copy mamberNames and baseData caches from given denotation, provided
            they are valid at given `phase`.
        """

        #[protected]# open def changedClassParents(info1: Type | Null, info2: Type | Null, completersMatter: Boolean): Boolean =
            """ Are `info1` and `info2` ClassInfo types with different parents?
                @param completersMatter  if `true`, consider parents changed if `info1` or `info2 `is a type completer
            """
            match info2:
            case (info2: ClassInfo):
                match info1:
                case (info1: ClassInfo): info1.declaredParents `ne` info2.declaredParents
                case _: completersMatter
            case _: completersMatter

        override open def initial: SymDenotation = super.initial.asSymDenotation

        override open def installAfter(phase: DenotTransformer)(using Context): Unit =
            """ Install this denotation as the result of the given denotation transformer."""
            super.installAfter(phase)

        override open def transformAfter(phase: DenotTransformer, f: SymDenotation => SymDenotation)(using Context): Unit =
            """ Apply a transformation `f` to all denotations in this group that start at or after
                given phase. Denotations are replaced while keeping the same validity periods.
            """
            super.transformAfter(phase, f)

        open def setFlagFrom(phase: DenotTransformer, flags: FlagSet)(using Context): Unit =
            """ Set flag `flags` in current phase and in all phases that follow"""
            setFlag(flags)
            transformAfter(phase, sd =>
                sd.setFlag(flags)
                sd
            )

        open def ensureNotPrivate(using Context): SymDenotation =
            """ If denotation is private, remove the Private flag and expand the name if necessary"""
            if (`is`(Private)): copySymDenotation(name = expandedName, initFlags = self.flags &~ Private)
            else: self

        open def children(using Context): List[Symbol] =
            """ If this is a sealed class, its known children in the order of textual occurrence"""
            def completeChildrenIn(owner: Symbol)(using Context) =
                # Possible children are: classes extending Scala classes and
                # Scala or Java enum values that are defined in owner.
                # If owner is a package, we complete only
                # children that are defined in the same file as their parents.
                def maybeChild(sym: Symbol) =
                    (sym.isClass and not self.`is`(JavaDefined) or sym.originDenotation.`is`(EnumVal)) and:
                        not owner.`is`(Package) or sym.originDenotation.infoOrCompleter.matchWith:
                            case (_: SymbolLoaders.SecondCompleter): sym.associatedFile == self.symbol.associatedFile
                            case _: False

                if owner.isClass:
                    for c in owner.info.decls.toList:
                        if maybeChild(c): c.ensureCompleted()
            end completeChildrenIn

            if `is`(Sealed) or isAllOf(JavaEnum) and isClass:
                if not `is`(ChildrenQueried):
                    # Make sure all visible children are completed, so that
                    # they show up in Child annotations. A possible child is visible if it
                    # is defined in the same scope as `cls` or in the companion object of `cls`.
                    completeChildrenIn(owner)
                    completeChildrenIn(companionClass)
                    setFlag(ChildrenQueried)
            annotations.collect:
                case Annotation.Child(child): child
            .reverse
        end children

        def sealedStrictDescendants(using Context): List[Symbol] =
            """ Recursively assemble all children of this symbol, Preserves order of insertion."""
            @tailrec def findLvlN(explore: mutable.ArrayDeque[Symbol], seen: mutable.Set[Symbol], acc: mutable.ListBuffer[Symbol]): List[Symbol] =
                if explore.isEmpty: acc.toList
                else:
                    sym = explore.head
                    explore1 = explore.dropInPlace(1)
                    lvlN = sym.children
                    notSeen = lvlN.filterConserve(not seen.contains(_))
                    if notSeen.isEmpty: findLvlN(explore1, seen, acc)
                    else:
                        findLvlN(explore1 ++= notSeen, local:
                            seen ++= notSeen
                            seen
                        , acc ++= notSeen)
            end findLvlN

            @tailrec def findLvl2(lvl1: List[Symbol], explore: List[Symbol], seenOrNull: mutable.Set[Symbol] | Null): List[Symbol] =
                """ Scans through `explore` to see if there are recursive children.
                    If a symbol in `explore` has children that are not contained in
                    `lvl1`, fallback to `findLvlN`, or else return `lvl1`.
                """
                match explore:
                case sym :: explore1:
                    lvl2 = sym.children
                    if lvl2.isEmpty: #[ no children, scan rest of explore1 ]# findLvl2(lvl1, explore1, seenOrNull)  # check if we have seen the children before
                    else:
                        seen = #[ initialise the seen set if not already ]# if seenOrNull != None: seenOrNull else: mutable.Set.`from`(lvl1)
                        notSeen = lvl2.filterConserve(not seen.contains(_))
                        if notSeen.isEmpty: #[ we found children, but we had already seen them, scan the rest of explore1 ]# findLvl2(lvl1, explore1, seen)
                        else:
                            #[ found unseen recursive children, we should fallback to the loop ]# findLvlN(
                                explore = mutable.ArrayDeque.`from`(explore1).appendAll(notSeen),
                                seen =
                                    seen ++= notSeen
                                    seen
                                , acc = mutable.ListBuffer.`from`(lvl1).appendAll(notSeen)
                            )
                case nil: lvl1
            end findLvl2

            lvl1 = children
            findLvl2(lvl1, lvl1, seenOrNull = None)
        end sealedStrictDescendants

        def sealedDescendants(using Context): List[Symbol] = self.symbol :: sealedStrictDescendants
        """ Same as `sealedStrictDescendants` but prepends this symbol as well."""

        open def javaSimpleName(using Context): String = name.mangledString
        open def javaClassName(using Context): String = fullName.mangledString
        open def javaBinaryName(using Context): String = javaClassName.replace(c'.', c'/')

    into open class ClassDenotation #[private[SymDenotations]]# (symbol: Symbol, maybeOwner: Symbol, name: Name, initFlags: FlagSet, initInfo: Type, initPrivateWithin: Symbol) extends SymDenotation(symbol, maybeOwner, name, initFlags, initInfo, initPrivateWithin):
        """ The contents of a class definition during a period"""
        from .util import EqHashMap
        # ----- caches -------------------------------------------------------

        private var myTypeParams: List[TypeSymbol] | Null := None
        private var fullNameCache: SimpleIdentityMap[QualifiedNameKind, Name] := SimpleIdentityMap.empty
        private var myMemberCache: EqHashMap[Name, PreDenotation] | Null := None
        private var myMemberCachePeriod: Period := Nowhere

        type BaseTypeMap = EqHashMap[CachedType, Type]
        """ A cache from types T to baseType(T, C)"""

        private var myBaseTypeCache: BaseTypeMap | Null := None
        private var myBaseTypeCachePeriod: Period := Nowhere
        private var baseDataCache: BaseData := BaseData.`None`
        private var memberNamesCache: MemberNames := MemberNames.`None`

        private def memberCache(using Context): EqHashMap[Name, PreDenotation] =
            if (myMemberCachePeriod != ctx.period):
                myMemberCache := EqHashMap()
                myMemberCachePeriod := ctx.period
            myMemberCache.nn

        private def baseTypeCache(using Context): BaseTypeMap =
            if not currentHasSameBaseTypesAs(myBaseTypeCachePeriod):
                myBaseTypeCache := new BaseTypeMap
                myBaseTypeCachePeriod := ctx.period
            myBaseTypeCache.nn

        open def invalidateBaseDataCache() =
            baseDataCache.invalidate()
            baseDataCache := BaseData.`None`

        private def invalidateMemberNamesCache() =
            memberNamesCache.invalidate()
            memberNamesCache := MemberNames.`None`

        open def invalidateBaseTypeCache(): Unit =
            myBaseTypeCache := None
            myBaseTypeCachePeriod := Nowhere

        open def invalidateMemberCaches()(using Context): Unit =
            myMemberCachePeriod := Nowhere
            invalidateMemberNamesCache()

        open def invalidateMemberCachesFor(sym: Symbol)(using Context): Unit =
            match myMemberCache:
            case None: ()
            case mc: mc.remove(sym.name)
            if not sym.flagsUNSAFE.`is`(Private):
                invalidateMemberNamesCache()
                if sym.isWrappedToplevelDef:
                    outerCache = sym.owner.owner.asClass.classDenot.myMemberCache
                    if outerCache != None: outerCache.remove(sym.name)

        override open def copyCaches(`from`: SymDenotation, phase: Phase)(using Context): {self} =
            match `from`:
            case (fromc: ClassDenotation):
                if (fromc.memberNamesCache.isValidAt(phase)): memberNamesCache := fromc.memberNamesCache
                if (fromc.baseDataCache.isValidAt(phase)):
                    baseDataCache := fromc.baseDataCache
                    myBaseTypeCache := fromc.baseTypeCache
            case _: ()
            self

        # ----- denotation fields and accessors ------------------------------

        if (initFlags.`is`(Module, butNot = Package)):
            assert(name.`is`(ModuleClassName), s"module naming inconsistency: {name.debugString}")

        open def classSymbol: ClassSymbol = symbol.asInstanceOf[ClassSymbol]
        """ The symbol asserted to have type ClassSymbol"""

        open def classInfo(using Context): ClassInfo = info.asInstanceOf[ClassInfo]
        """ The info asserted to have type ClassInfo"""

        private def typeParamsFromDecls(using Context) =
            """ The type parameters in this class, in the order they appear in the current
                scope `decls`. This might be temporarily the incorrect order when
                reading Scala2 pickled info. The problem is fixed by `ensureTypeParamsInCorrectOrder`,
                which is called once an unpickled symbol has been completed.
            """
            unforcedDecls.filter(sym => sym.`is`(TypeParam) and sym.owner == symbol).asInstanceOf[List[TypeSymbol]]

        override def typeParams(using Context): List[TypeSymbol] =
            """ The type parameters of this class"""
            if (myTypeParams == None):  # fast return for modules to avoid scanning package decls
                myTypeParams :=
                    if (ctx.erasedTypes or `is`(Module)): Nil
                    else:
                        di = initial
                        if (self `ne` di): di.typeParams
                        else:
                            match infoOrCompleter:
                            case (info: TypeParamsCompleter): info.completerTypeParams(symbol)
                            case _: typeParamsFromDecls
            myTypeParams.nn

        override #[protected[dotc]]# def info_=(tp: Type): Unit =
            if (changedClassParents(infoOrCompleter, tp, completersMatter = True)): invalidateBaseDataCache()
            invalidateMemberNamesCache()
            myTypeParams := None  # changing the info might change decls, and with it typeParams
            super.info_=(tp)

        open def parentTypes(using Context): List[Type] =
            """ The types of the parent classes."""
            match info:
            case (classInfo: ClassInfo): classInfo.declaredParents
            case _: Nil

        open def parentSyms(using Context): List[Symbol] =
            """ The symbols of the parent classes."""
            parentTypes.map(_.classSymbol)

        open def superClass(using Context): Symbol =
            """ The symbol of the superclass, NoSymbol if no superclass exists"""
            match parentTypes:
            case parentType :: _:
                parentCls = parentType.classSymbol
                if parentCls.`is`(Trait): NoSymbol else: parentCls
            case _: NoSymbol

        open def givenSelfType(using Context): Type =
            """ The explicitly given self type (self types of modules are assumed to be
                explicitly given here).
            """
            match classInfo.selfInfo:
            case (tp: Type): tp
            case (_self_ : Symbol): _self_.info

        # ------ class-specific operations -----------------------------------

        private var myThisType: Type | Null := None

        override open def thisType(using Context): Type =
            """ The this-type depends on the kind of class:
                - for a package class `p`:  ThisType(TypeRef(Noprefix, p))
                - for all other classes `c` with owner `o`: ThisType(TypeRef(o.thisType, c))
            """
            if (myThisType == None): myThisType := computeThisType
            myThisType.nn

        private def computeThisType(using Context): Type =
            cls = symbol.asType
            pre = if (self.`is`(Package)): NoPrefix else: owner.thisType
            ThisType.raw(TypeRef(pre, cls))

        private var myTypeRef: TypeRef | Null := None

        override open def typeRef(using Context): TypeRef =
            if (myTypeRef == None): myTypeRef := super.typeRef
            myTypeRef.nn

        override open def appliedRef(using Context): Type = classInfo.appliedRef

        private def baseData(using onBehalf: BaseData, ctx: Context): (List[ClassSymbol], BaseClassSet) =
            if (not baseDataCache.isValid): baseDataCache := BaseData.newCache()
            baseDataCache(self)

        open def baseClasses(using onBehalf: BaseData, ctx: Context): List[ClassSymbol] =
            """ The base classes of this class in linearization order,
                with the class itself as first element.
            """
            baseData._1

        open def baseClassesLength(using BaseData, Context): Int =
            """ Like `baseClasses.length` but more efficient."""
            # `+ 1` because the baseClassSet does not include the current class unlike baseClasses
            baseClassSet.length + 1

        private def baseClassSet(using onBehalf: BaseData, ctx: Context): BaseClassSet =
            """ A bitset that contains the superId's of all base classes"""
            baseData._2

        open def computeBaseData(using onBehalf: BaseData, ctx: Context): (List[ClassSymbol], BaseClassSet) =
            def emptyParentsExpected =
                `is`(Package) or (symbol == defn.AnyClass) or ctx.erasedTypes and (symbol == defn.ObjectClass)

            parents = parentTypes
            if (parents.isEmpty and not emptyParentsExpected): onBehalf.signalProvisional()
            builder = new BaseDataBuilder

            def traverse(parents: List[Type]): Unit =
                match parents:
                case p :: parents1:
                    match p.classSymbol:
                    case (pcls: ClassSymbol): builder.addAll(pcls.baseClasses)
                    case _:
                        # The parent type couldn't be resolved to a class, e.g.
                        # because a transitive dependency was removed from the
                        # classpath. Report a `BadSymbolicReference` (mirroring the
                        # pattern used by `StubInfo.complete` above) rather than
                        # crashing with an internal assertion. See scala/scala3#20010.
                        def ignoreBadParent =
                            isRefinementClass or p.isError or ctx.mode.`is`(Mode.Interactive) or ctx.tolerateErrorsForBestEffort

                        match p:
                        case (p: TypeRef) if p.symbol == NoSymbol and not ignoreBadParent:
                            stubOwner = p.prefix.classSymbol.orElse(p.prefix.termSymbol.moduleClass).orElse(defn.RootClass)
                            assocFile = symbol.associatedFile

                            stub =
                                newStubSymbol(stubOwner, p.name, if assocFile == None: None else: CompilationUnitInfo(assocFile))

                            report.error(BadSymbolicReference(stub.denot), symbol.srcPos)
                        case _: assert(ignoreBadParent, s"{self} has non-class parent: {p}")
                    traverse(parents1)
                case nil: ()

            traverse(parents)
            (classSymbol :: builder.baseClasses, builder.baseClassSet)

        override def derivesFrom(base: Symbol)(using Context): Boolean =
            not isAbsent() and base.isClass and ((symbol `eq` base) or baseClassSet.contains(base))

        override def isSubClass(base: Symbol)(using Context): Boolean =
            derivesFrom(base)
            or base.isClass and ((symbol `eq` defn.NothingClass) or (symbol `eq` defn.NullClass) and (not ctx.mode.`is`(Mode.SafeNulls) or ctx.phase.erasedTypes) and (base `ne` defn.NothingClass))

        def mayHaveCommonChild(that: ClassSymbol)(using Context): Boolean =
            """ Is it possible that a class inherits both `this` and `that`?

                @note The test is based on single-class inheritance and the closed
                      hierarchy of final classes.

                @return The result may contain false positives, but never false negatives.
            """
            self.`is`(Trait) and not that.isEffectivelyFinal or that.`is`(Trait) and not self.isEffectivelyFinal or self.derivesFrom(that)
            or that.derivesFrom(self.symbol)

        override def typeParamCreationFlags: FlagSet = ClassTypeParamCreationFlags

        #[protected]# open def proceedWithEnter(sym: Symbol, mscope: MutableScope)(using Context): Boolean =
            True
        """ Hook to do a pre-enter test. Overridden in PackageDenotation"""

        override def isValueClass(using Context): Boolean =
            di = initial.asClass
            anyVal = defn.AnyValClass
            if di.baseDataCache.isValid and not ctx.erasedTypes:
                # fast path that does not demand time travel
                (symbol `eq` anyVal) or di.baseClassSet.contains(anyVal)
            else:
                # We call derivesFrom at the initial phase both because AnyVal does not exist
                # after Erasure and to avoid cyclic references caused by forcing denotations
                atPhase(di.validFor.firstPhaseId)(di.derivesFrom(anyVal))

        open def enter(sym: Symbol, scope: Scope = EmptyScope)(using Context): Unit =
            """ Enter a symbol in current scope, and future scopes of same denotation.
                Note: We require that this does not happen after the first time
                someone does a findMember on a subclass.
                @param scope   The scope in which symbol should be entered.
                               If this is EmptyScope, the scope is `decls`.
            """
            mscope =
                match scope:
                case (scope: MutableScope): scope
                case _: unforcedDecls.openForMutations

            if (proceedWithEnter(sym, mscope)):
                enterNoReplace(sym, mscope)
                nxt = self.nextInRun
                if (nxt.validFor > self.validFor): self.nextInRun.asSymDenotation.asClass.enter(sym)

        open def enterNoReplace(sym: Symbol, scope: MutableScope)(using Context): Unit =
            """ Enter a symbol in given `scope` without potentially replacing the old copy."""
            scope.enter(sym)
            invalidateMemberCachesFor(sym)

        open def replace(prev: Symbol, replacement: Symbol)(using Context): Unit =
            """ Replace symbol `prev` (if defined in current class) by symbol `replacement`.
                If `prev` is not defined in current class, do nothing.
                @pre `prev` and `replacement` have the same name.
            """
            unforcedDecls.openForMutations.replace(prev, replacement)
            match myMemberCache:
            case None: ()
            case mc: mc.remove(replacement.name)

        open def delete(sym: Symbol)(using Context): Unit =
            """ Delete symbol from current scope.
                Note: We require that this does not happen after the first time
                someone does a findMember on a subclass.
            """
            scope = info.decls.openForMutations
            scope.unlink(sym, sym.name)
            if sym.name != sym.originalName: scope.unlink(sym, sym.originalName)
            match myMemberCache:
            case None: ()
            case mc: mc.remove(sym.name)
            if (not sym.flagsUNSAFE.`is`(Private)): invalidateMemberNamesCache()

        open def ensureTypeParamsInCorrectOrder()(using Context): Unit =
            """ Make sure the type parameters of this class appear in the order given
                by `typeParams` in the scope of the class. Reorder definitions in scope if necessary.
            """
            tparams = typeParams
            if (not ctx.erasedTypes and not typeParamsFromDecls.corresponds(tparams)(_.name == _.name)):
                decls = info.decls
                decls1 = newScope
                for tparam in typeParams: decls1.enter(decls.lookup(tparam.name))
                for sym in decls: if (not tparams.contains(sym)): decls1.enter(sym)
                info := classInfo.derivedClassInfo(decls = decls1)
                myTypeParams := None

        def membersNamed(name: Name)(using Context): PreDenotation =
            """ All members of this class that have the given name.
                The elements of the returned pre-denotation all
                have existing symbols.
            """
            Stats.record("membersNamed")
            if Config.cacheMembersNamed:
                var denots: PreDenotation | Null := memberCache.lookup(name)
                if denots == None:
                    denots := computeMembersNamed(name)
                    memberCache(name) := denots
                else if Config.checkCacheMembersNamed:
                    denots1 = computeMembersNamed(name)
                    assert(
                        denots.exists == denots1.exists,
                        s"cache inconsistency: cached: {denots}, computed {denots1}, name = {name}, owner = {self}"
                    )
                denots
            else: computeMembersNamed(name)

        def nonPrivateMembersNamed(name: Name)(using Context): PreDenotation =
            """ All non-private members of this class that have the given name.
                The elements of the returned pre-denotation all have existing symbols.
            """
            membersNamedNoShadowingBasedOnFlags(name, excluded = Private)

        def membersNamedNoShadowingBasedOnFlags(name: Name, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): PreDenotation =
            """ All members of this class that have the given name and match the
                `required` and `excluded` flag sets; members excluded based on the
                flag sets do not shadow inherited members that would not be excluded.

                The elements of the returned pre-denotation all have existing symbols.
            """
            mbr = membersNamed(name)
            filtered = mbr.filterWithFlags(required, excluded)
            if filtered `eq` mbr: mbr else: addInherited(name, filtered, required, excluded)

        private[core] open def computeMembersNamed(name: Name)(using Context): PreDenotation =
            Stats.record("computeMembersNamed")
            ownDenots = info.decls.denotsNamed(name)
            if debugTrace: println(s"{self}.member({name}), ownDenots = {ownDenots}")
            addInherited(name, ownDenots)

        private def addInherited(name: Name, ownDenots: PreDenotation, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): PreDenotation =
            def collect(denots: PreDenotation, parents: List[Type]): PreDenotation =
                match parents:
                case p :: ps:
                    denots1 = collect(denots, ps)
                    match p.classSymbol.denot:
                    case (parentd: ClassDenotation):
                        inherited = parentd.membersNamedNoShadowingBasedOnFlags(name, required, excluded | Private)
                        denots1.union(inherited.mapInherited(ownDenots, denots1, thisType))
                    case _: denots1
                case nil: denots

            if name.isConstructorName: ownDenots
            else:
                denots = collect(ownDenots, info.parents)
                if name.isTermName and isJavaStaticsClass:
                    javaStaticsParents.foldLeft(denots): (denots1, parentStatics) =>
                        inherited = inheritedJavaStatics(parentStatics, name, required, excluded)
                        denots1.union(inherited.mapInherited(ownDenots, denots1, thisType))
                else: denots

        private def inheritedJavaStatics(parentStatics: ClassDenotation, name: Name, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): PreDenotation =
            # constructor proxies are not static members and are not inherited
            inherited =
                parentStatics.membersNamedNoShadowingBasedOnFlags(name, required, excluded | Private | PhantomSymbol).filterWithPredicate: d =>
                    # package access members are only inherited within their package (JLS 8.4.8)
                    sym = d.symbol
                    not sym.privateWithin.exists or sym.`is`(Protected)
                    or sym.privateWithin == symbol.enclosingPackageClass

            if parentStatics.companionClass.`is`(Trait):
                # static interface methods are not inherited (JLS 8.4.8), static fields are (JLS 8.3)
                inherited.filterWithFlags(EmptyFlags, Method)
            else: inherited

        private def javaStaticsParents(using Context): List[ClassDenotation] =
            match companionClass.denot:
            case (cls: ClassDenotation):
                cls.parentSyms.collect:
                    case psym if psym.`is`(JavaDefined) and psym.companionModule.exists:
                        psym.companionModule.moduleClass.asClass.classDenot
            case _: Nil

        override def findMember(name: Name, pre: Type, required: FlagSet, excluded: FlagSet)(using Context): Denotation =
            raw = if excluded.`is`(Private): nonPrivateMembersNamed(name) else: membersNamed(name)

            pre1 =
                match pre:
                case (pre: OrType): pre.widenUnion
                case _: pre

            raw.filterWithFlags(required, excluded).asSeenFrom(pre1).toDenot(pre1)

        def findMemberNoShadowingBasedOnFlags(name: Name, pre: Type, required: FlagSet = EmptyFlags, excluded: FlagSet = EmptyFlags)(using Context): Denotation =
            membersNamedNoShadowingBasedOnFlags(name, required, excluded).asSeenFrom(pre).toDenot(pre)

        def baseTypeOf(tp: Type)(using Context): Type =
            """ Compute tp.baseType(this)"""
            btrCache = baseTypeCache

            def inCache(tp: Type) =
                match tp:
                case (tp: CachedType): btrCache.contains(tp)
                case _: False

            def record(tp: CachedType, baseTp: Type) =
                if (Stats.monitored):
                    Stats.record("basetype cache entries")
                    if (not baseTp.exists): Stats.record("basetype cache NoTypes")
                if not (tp.isProvisional or CapturingType.isUncachable(tp) or ctx.gadt.isNarrowing):
                    btrCache(tp) := baseTp
                else: btrCache.remove(tp)
                # Remove any potential sentinel value

            def ensureAcyclic(baseTp: Type) =
                if (baseTp `eq` NoPrefix): raise CyclicReference(self)
                baseTp

            def recur(tp: Type): Type =
                try:
                    match tp:
                    case (tp: CachedType):
                        val baseTp: Type | Null = btrCache.lookup(tp)
                        if (baseTp != None): return ensureAcyclic(baseTp)
                    case _: ()
                    if (Stats.monitored):
                        Stats.record("computeBaseType, total")
                        Stats.record(s"computeBaseType, {tp.getClass}")
                    normed = tp.tryNormalize
                    if (normed.exists): return recur(normed)
                    match tp:
                    case TypeRef(prefix, _) as tp:
                        def foldGlb(bt: Type, ps: List[Type]): Type =
                            match ps:
                            case p :: ps1: foldGlb(bt & recur(p.stripCapturing), ps1)
                            case _: bt

                        def computeTypeRef =
                            btrCache(tp) := NoPrefix
                            tpSym = tp.symbol
                            match tpSym.denot:
                            case (clsd: ClassDenotation):
                                def isOwnThis =
                                    match prefix:
                                    case (prefix: ThisType): prefix.cls `eq` clsd.owner
                                    case NoPrefix: True
                                    case _: False

                                baseTp =
                                    if (tpSym `eq` symbol): tp
                                    else if (isOwnThis):
                                        if (clsd.baseClassSet.contains(symbol)):
                                            if (symbol.isStatic and symbol.typeParams.isEmpty): symbol.typeRef
                                            else: foldGlb(NoType, clsd.info.parents)
                                        else: NoType
                                    else: recur(clsd.typeRef).asSeenFrom(prefix, clsd.owner)

                                record(tp, baseTp)
                                baseTp
                            case _:
                                superTp = tp.superType
                                baseTp = recur(superTp)
                                if (inCache(superTp)): record(tp, baseTp) else: btrCache.remove(tp)
                                baseTp

                        computeTypeRef
                    case AppliedType(tycon, args) as tp:
                        def computeApplied =
                            btrCache(tp) := NoPrefix

                            baseTp =
                                if (tycon.typeSymbol `eq` symbol) and not tycon.isLambdaSub: tp
                                else:
                                    match (tycon.typeParams: @unchecked):
                                    case LambdaParam(_, _) :: _: recur(tp.superType)
                                    case (tparams: List[Symbol @unchecked]): recur(tycon).substApprox(tparams, args)

                            record(tp, baseTp)
                            baseTp

                        computeApplied
                    case (tp: TypeParamRef): #[ uncachable, since baseType depends on context bounds ]# recur(TypeComparer.bounds(tp).hi)
                    case CapturingType(parent, refs): tp.derivedCapturingType(recur(parent), refs)
                    case (tp: TypeProxy):
                        def computeTypeProxy =
                            ctx.handleRecursive("type proxy of", tp):
                                superTp = tp.superType
                                baseTp = recur(superTp)
                                match tp:
                                case (tp: CachedType) if baseTp.exists and inCache(superTp): record(tp, baseTp)
                                case _: ()
                                baseTp

                        computeTypeProxy
                    case (tp: AndOrType):
                        def computeAndOrType: Type =
                            tp1 = tp.tp1
                            tp2 = tp.tp2
                            if not tp.isAnd:
                                if tp1.isBottomType and (tp1 `frozen_<:<` tp2): return recur(tp2)
                                if tp2.isBottomType and (tp2 `frozen_<:<` tp1): return recur(tp1)

                            baseTp =
                                if symbol.isStatic and tp.derivesFrom(symbol) and symbol.typeParams.isEmpty: symbol.typeRef
                                else:
                                    baseTp1 = recur(tp1)
                                    baseTp2 = recur(tp2)
                                    combined = if (tp.isAnd): baseTp1 & baseTp2 else: baseTp1 | baseTp2
                                    match combined:
                                    case (combined: AndOrType) if (combined.tp1 `eq` tp1) and (combined.tp2 `eq` tp2) and (combined.isAnd == tp.isAnd):
                                        tp
                                    case _: combined

                            if (baseTp.exists and inCache(tp1) and inCache(tp2)): record(tp, baseTp)
                            baseTp

                        computeAndOrType
                    case JavaArrayType(_) if symbol == defn.ObjectClass: self.typeRef
                    case _: NoType
                except Exception as ex:
                    match tp:
                    case (tp: CachedType): btrCache.remove(tp)
                    case _: ()
                    raise ex

            trace.onDebug(s"{tp}.baseType({self})"):
                Stats.record("baseTypeOf")
                recur(tp)

        open def memberNames(keepOnly: NameFilter)(using onBehalf: MemberNames, ctx: Context): Set[Name] =  # don't cache package member names; they might change
            if (self.`is`(PackageClass) or not Config.cacheMemberNames): computeMemberNames(keepOnly)
            else:
                if (not memberNamesCache.isValid): memberNamesCache := MemberNames.newCache()
                memberNamesCache(keepOnly, self)

        open def computeMemberNames(keepOnly: NameFilter)(using onBehalf: MemberNames, ctx: Context): Set[Name] =
            var names := Set.empty[Name]
            inline def maybeAdd(name: Name) = if keepOnly(thisType, name): names += name
            ctx.handleRecursive("member names of", self):
                for ptype in parentTypes:
                    match ptype.classSymbol:
                    case (pcls: ClassSymbol): for name in pcls.memberNames(keepOnly): maybeAdd(name)
                    case _: ()
                # Parent failed to resolve to a class (the missing
                # reference has been reported by computeBaseData).
                # Skip here to avoid a secondary MatchError.
                # See scala/scala3#20010.
                if isJavaStaticsClass:
                    for parentStatics in javaStaticsParents:
                        for name in parentStatics.memberNames(keepOnly):
                            if name.isTermName and inheritedJavaStatics(parentStatics, name).exists: maybeAdd(name)

                # implicits in package objects are added by the overriding `memberNames` in `PackageClassDenotation`
                ownSyms =
                    if (keepOnly `eq` implicitFilter):
                        if (self.`is`(Package)): Iterator.empty
                        else: info.decls.iterator.filter(_.isOneOf(GivenOrImplicitVal))
                    else: info.decls.iterator

                for sym in ownSyms: maybeAdd(sym.name)
                names

        override def fullNameSeparated(kind: QualifiedNameKind)(using Context): Name =
            cached = fullNameCache(kind)
            if (cached != None): cached
            else:
                fn = super.fullNameSeparated(kind)
                fullNameCache := fullNameCache.updated(kind, fn)
                fn

        # to avoid overloading ambiguities
        override open def fullName(using Context): Name = super.fullName

        override open def primaryConstructor(using Context): Symbol =
            def constrNamed(cname: TermName) = info.decls.denotsNamed(cname).last.symbol
            # denotsNamed returns Symbols in reverse order of occurrence
            if (self.`is`(Package)): NoSymbol
            else: constrNamed(nme.CONSTRUCTOR).orElse(constrNamed(nme.TRAIT_CONSTRUCTOR))

        open def paramAccessors(using Context): List[Symbol] =
            """ The term parameter accessors of this class.
                Both getters and setters are returned in this list.
            """
            unforcedDecls.filter(_.`is`(ParamAccessor))

        open def paramGetters(using Context): List[Symbol] =
            """ The term parameter getters of this class."""
            paramAccessors.filterNot(_.isSetter)

        open def ensureFreshScopeAfter(phase: DenotTransformer)(using Context): Unit =
            """ If this class has the same `decls` scope reference in `phase` and
                `phase.next`, install a new denotation with a cloned scope in `phase.next`.
            """
            if (ctx.phaseId != phase.next.id): atPhase(phase.next)(ensureFreshScopeAfter(phase))
            else:
                prevClassInfo = atPhase(phase)(current.asInstanceOf[ClassDenotation].classInfo)
                val ClassInfo(pre, _, ps, decls, selfInfo) = classInfo
                if (prevClassInfo.decls `eq` decls):
                    copySymDenotation(info = ClassInfo(pre, classSymbol, ps, decls.cloneScope, selfInfo)).copyCaches(self, phase.next).installAfter:
                        phase

        private var myCompanion: Symbol := NoSymbol

        override open def registerCompanion(companion: Symbol)(using Context) =
            """ Register companion class"""
            if (companion.isClass and not isAbsent(canForce = False) and not companion.isAbsent(canForce = False)):
                myCompanion := companion

        private[core] open def unforcedRegisteredCompanion: Symbol = myCompanion

        override open def registeredCompanion(using Context) =
            if not myCompanion.exists: ensureCompleted()
            myCompanion

        override open def registeredCompanion_=(c: Symbol) = myCompanion := c

    class PackageClassDenotation #[private[SymDenotations]]# (symbol: Symbol, ownerIfExists: Symbol, name: Name, initFlags: FlagSet, initInfo: Type, initPrivateWithin: Symbol) extends ClassDenotation(symbol, ownerIfExists, name, initFlags, initInfo, initPrivateWithin):
        """ The denotation of a package class.
            It overrides ClassDenotation to take account of package objects when looking for members
        """
        private var packageObjsCache: List[ClassDenotation] := uninitialized
        private var packageObjsRunId: RunId := NoRunId
        private var ambiguityWarningIssued: Boolean := False

        def packageObjs(using Context): List[ClassDenotation] =
            """ The package objects in this class"""
            if (packageObjsRunId != ctx.runId):
                packageObjsRunId := ctx.runId
                packageObjsCache := Nil  # break cycle in case we are looking for package object itself
                packageObjsCache :=
                    pkgObjBuf = new mutable.ListBuffer[ClassDenotation]
                    for sym in info.decls:  # don't use filter, since that loads classes with `$`s in their name
                        denot = sym.lastKnownDenotation  # don't use `sym.denot`, as this brings forward classes too early
                        if (denot.isType and denot.name.isPackageObjectName): pkgObjBuf += sym.asClass.classDenot
                    pkgObjBuf.toList
            packageObjsCache

        def packageObjFor(sym: Symbol)(using Context): Symbol =
            """ The package object (as a term symbol) in this package that might contain
                `sym` as a member.
            """
            owner = sym.maybeOwner
            if (owner.`is`(Package)): NoSymbol
            else if (owner.isPackageObject): owner.sourceModule
            else:
                #[ owner could be class inherited by package object (until package object inheritance is removed) ]# match packageObjs.find(_.name == packageTypeName):
                case Some(pobj): pobj.sourceModule
                case _: NoSymbol

        override def computeMembersNamed(name: Name)(using Context): PreDenotation =
            """ Looks in both the package object and the package for members. The precise algorithm
                is as follows:

                If this is the scala package look in the package first, and if nothing is found
                there, look in the package object second. Otherwise, look in the both the package object
                and the package and form a union of the results.

                The reason for the special treatment of the scala package is that if we
                complete it too early, we freeze its superclass Any, so that no members can
                be entered in it. As a consequence, there should be no entry in the scala package
                object that hides a class or object in the scala package of the same name, because
                the behavior would then be unintuitive for such members.
            """
            def recur(pobjs: List[ClassDenotation], acc: PreDenotation): PreDenotation =
                match pobjs:
                case pcls :: pobjs1:
                    if (pcls.isCompleting): recur(pobjs1, acc)
                    else:
                        pobjMembers =  # Drop members of top classes
                            pcls.nonPrivateMembersNamed(name).filterWithPredicate: d =>
                                not defn.topClasses.contains(d.symbol.maybeOwner)

                        recur(pobjs1, acc.union(pobjMembers))
                case nil:
                    directMembers = super.computeMembersNamed(name)
                    if not acc.exists: directMembers
                    else:
                        match acc.union(directMembers.filterWithPredicate(not _.symbol.isAbsent())):
                        case (d: DenotUnion): dropStale(d)
                        case d: d

            def dropStale(multi: DenotUnion): PreDenotation =
                """ Filter symbols making up a DenotUnion to remove alternatives from stale classfiles.
                    This proceeds as follow:

                     - prefer alternatives that are currently compiled over ones that have been compiled before.
                     - if no alternative is compiled now, and they all come from the same file, keep all of them
                     - if no alternative is compiled now, and they come from different files, keep the
                       ones from the youngest file, but issue a warning that one of the class files
                       should be removed from the classpath.
                """
                # if a symbol does not have an associated file, assume it is defined
                # in the current run anyway. This is true for packages, and also can happen for pickling and
                # from-tasty tests that generate a fresh symbol and then re-use it in the next run.
                compiledNow =
                    multi.filterWithPredicate(d => d.symbol.isDefinedInCurrentRun or d.symbol.associatedFile == None)

                if compiledNow.exists: compiledNow
                else:
                    assocFiles =
                        multi.filterWithPredicate(_.symbol.maybeOwner.isPackageObject).aggregate(
                            d => if d.symbol.associatedFile == None: Set.empty else: Set(d.symbol.associatedFile.nn),
                            _ `union` _
                        )

                    if assocFiles.size <= 1: multi  # they are all overloaded variants from the same file
                    else:
                        # pick the variant(s) from the youngest class file
                        lastModDate = assocFiles.map(_.lastModified).max
                        youngest = assocFiles.filter(_.lastModified == lastModDate)
                        chosen = youngest.head

                        def ambiguousFilesMsg(f: AbstractFile) =
                            i"Toplevel definition {name} is defined in\n                 |  {chosen}\n                 |and also in\n                 |  {f}"

                        if youngest.size > 1:
                            raise:
                                TypeError:
                                    em"{ambiguousFilesMsg(youngest.tail.head)}\n                                  |One of these files should be removed from the classpath."

                        # Warn if one of the older files comes from a different container.
                        # In that case picking the youngest file is not necessarily what we want,
                        # since the older file might have been loaded from a jar earlier in the
                        # classpath.
                        def sameContainer(f: AbstractFile): Boolean =
                            try: f.container == chosen.container
                            except Exception as ex: True

                        if not ambiguityWarningIssued:
                            for conflicting in assocFiles.find(not sameContainer(_)):
                                report.warning:
                                    em"{ambiguousFilesMsg(conflicting)}\n                                   |Keeping only the definition in {chosen}"
                                ambiguityWarningIssued := True
                        multi.filterWithPredicate(_.symbol.associatedFile == chosen)
            end dropStale

            if name == nme.CONSTRUCTOR: NoDenotation  # packages don't have constructors, even if package objects do.
            else if symbol `eq` defn.ScalaPackageClass:
                # revert order: search package first, then nested package objects
                denots = super.computeMembersNamed(name)
                if denots.exists: denots else: recur(packageObjs, NoDenotation)
            else: recur(packageObjs, NoDenotation)
        end computeMembersNamed

        override def memberNames(keepOnly: NameFilter)(using onBehalf: MemberNames, ctx: Context): Set[Name] =
            """ The union of the member names of the package and the package object"""
            def recur(pobjs: List[ClassDenotation], acc: Set[Name]): Set[Name] =
                match pobjs:
                case pcls :: pobjs1: recur(pobjs1, acc.union(pcls.memberNames(keepOnly)))
                case nil: acc

            recur(packageObjs, super.memberNames(keepOnly))

        override def proceedWithEnter(sym: Symbol, mscope: MutableScope)(using Context): Boolean =
            """ If another symbol with the same name is entered, unlink it.
                If symbol is a package object, invalidate the packageObj cache.
                @return  `sym` is not already entered
            """
            entry = mscope.lookupEntry(sym.name)
            if (entry != None):
                if (entry.sym == sym): return False
                mscope.unlink(entry)
            if (sym.name.isPackageObjectName): packageObjsRunId := NoRunId
            True

        def unlinkFromFile(path: String)(using Context): Unit =
            """ Unlink all package members defined in `path` in a previous run."""
            scope = unforcedDecls.openForMutations
            for sym in scope.toList.iterator:
                # We need to be careful to not force the denotation of `sym` here,
                # otherwise it will be brought forward to the current run.
                if sym.defRunId != ctx.runId and sym.isClass and sym.asClass.compUnitInfo != None:
                    file = sym.asClass.compUnitInfo.nn.associatedFile
                    if file != None and file.path == path: scope.unlink(sym, sym.lastKnownDenotation.name)

    @sharable object NoDenotation extends SymDenotation(NoSymbol, NoSymbol, "<none>".toTermName, Permanent, NoType):
        override def isTerm: Boolean = False
        override def exists: Boolean = False
        override def owner: Symbol = raise new AssertionError("NoDenotation.owner")
        override def computeAsSeenFrom(pre: Type)(using Context): SingleDenotation = self
        override def mapInfo(f: Type => Type)(using Context): SingleDenotation = self
        override def asSeenFrom(pre: Type)(using Context): AsSeenFromResult = self
        override def matches(other: SingleDenotation)(using Context): Boolean = False
        override def targetName(using Context): Name = EmptyTermName

        override def mapInherited(ownDenots: PreDenotation, prevDenots: PreDenotation, pre: Type)(using Context): SingleDenotation =
            self

        override def filterWithPredicate(p: SingleDenotation => Boolean): SingleDenotation = self
        override def filterDisjoint(denots: PreDenotation)(using Context): SingleDenotation = self

        override def filterWithFlags(required: FlagSet, excluded: FlagSet)(using Context): SingleDenotation =
            self

        NoSymbol.denot := self
        validFor := Period.allInRun(NoRunId)

    def canBeLocal(name: Name, flags: FlagSet)(using Context) =
        """ Can a private symbol with given name and flags be inferred to be local,
            if all references to such symbols are via `this`?
            This holds for all symbols except
             - constructors, since they can never be referred to as members of their
               own, fully elaborated `this`.
             - parameters and parameter accessors, since their Local status is already
               determined by whether they have a `val` or `var` or not.
        """
        not name.isConstructorName and not flags.`is`(Param) and not flags.`is`(ParamAccessor)

    def SymDenotation(symbol: Symbol, owner: Symbol, name: Name, initFlags: FlagSet, initInfo: Type, initPrivateWithin: Symbol = NoSymbol)(using Context): SymDenotation =
        """ Factory method for SymDenotion creation. All creations
            should be done via this method.
        """
        result =
            if (symbol.isClass):
                if (initFlags.`is`(Package)):
                    new PackageClassDenotation(symbol, owner, name, initFlags, initInfo, initPrivateWithin)
                else: new ClassDenotation(symbol, owner, name, initFlags, initInfo, initPrivateWithin)
            else: new SymDenotation(symbol, owner, name, initFlags, initInfo, initPrivateWithin)

        result.validFor := currentStablePeriod
        result

    def stillValid(denot: SymDenotation)(using Context): Boolean =
        if (denot.isOneOf(ValidForeverFlags) or denot.isRefinementClass or denot.isImport): True
        else:
            initial = denot.initial
            firstPhaseId = initial.validFor.firstPhaseId.max(typerPhase.id)
            if firstPhaseId > ctx.lastPhaseId: False
            else if (initial `ne` denot) or ctx.phaseId != firstPhaseId:
                atPhase(firstPhaseId)(stillValidInOwner(initial))
            else: stillValidInOwner(denot)

    private[SymDenotations] def stillValidInOwner(denot: SymDenotation)(using Context): Boolean =
        try:
            owner = denot.maybeOwner.denot
            stillValid(owner)
            and (not owner.isClass or owner.isRefinementClass or owner.`is`(Scala2x) or owner.unforcedDecls.contains(denot.name, denot.symbol) or (denot.`is`(Synthetic) and denot.`is`(ModuleClass) and denot.companionClass.exists and stillValidInOwner(denot.companionClass)) or denot.isSelfSym or denot.isLocalDummy)
        except StaleSymbol as ex: False

    def traceInvalid(denot: Denotation)(using Context): Boolean =
        """ Explain why symbol is invalid; used for debugging only"""
        def show(d: Denotation) = s"{d}#{d.symbol.id}"

        def explain(msg: String) =
            println(s"{show(denot)} is invalid at {ctx.period} because {msg}")
            False

        match denot:
        case (denot: SymDenotation):
            def explainSym(msg: String) = explain(s"{msg}\ndefined = {denot.definedPeriodsString}")
            if (denot.isOneOf(ValidForeverFlags) or denot.isRefinementClass): True
            else:
                initial = denot.initial
                if ((initial `ne` denot) or ctx.phaseId != initial.validFor.firstPhaseId):
                    atPhase(initial.validFor.firstPhaseId)(traceInvalid(initial))
                else:
                    try:
                        owner = denot.owner.denot
                        if (not traceInvalid(owner)): explainSym("owner is invalid")
                        else if (not owner.isClass or owner.isRefinementClass or denot.isSelfSym): True
                        else if (owner.unforcedDecls.lookupAll(denot.name) `contains` denot.symbol): True
                        else:
                            explainSym:
                                s"decls of {show(owner)} are {owner.unforcedDecls.lookupAll(denot.name).toList}, do not contain {denot.symbol}"
                    except StaleSymbol as ex: explainSym(s"{ex} was thrown")
        case _: explain("denotation is not a SymDenotation")

    def staleOK(using Context): Boolean =
        """ Configurable: Accept stale symbol with warning if in IDE
            Always accept stale symbols when testing pickling.
        """
        Config.ignoreStaleInIDE and ctx.mode.`is`(Mode.Interactive) or ctx.settings.YtestPickler.value

    def acceptStale(denot: SingleDenotation)(using Context): Boolean =
        """ Possibly accept stale symbol with warning if in IDE"""
        staleOK and:
            report.debugwarn(denot.staleSymbolMsg)
            True

    # ---- Completion --------------------------------------------------------

    abstract class LazyType extends UncachedGroundType, (Symbol => LazyType), ((TermSymbol, ClassSymbol) => LazyType):
        """ Instances of LazyType are carried by uncompleted symbols.
            Note: LazyTypes double up as (constant) functions from Symbol and
            from (TermSymbol, ClassSymbol) to LazyType. That way lazy types can be
            directly passed to symbol creation methods in Symbols that demand instances
            of these function types.
        """
        private val _self_ : {self} = self

        def complete(denot: SymDenotation)(using Context): Unit
        """ Sets all missing fields of given denotation"""

        open def apply(sym: Symbol): LazyType = self
        open def apply(module: TermSymbol, modcls: ClassSymbol): LazyType = self
        private var myDecls: Scope := EmptyScope
        private var mySourceModule: Symbol | Null := None
        private var myModuleClass: Symbol | Null := None
        private var mySourceModuleFn: (Context => Symbol) | Null := None
        private var myModuleClassFn: (Context => Symbol) | Null := None

        open def completerTypeParams(sym: Symbol)(using Context): List[TypeParamInfo] =  # return `Nil` instead of throwing a cyclic reference
            """ The type parameters computed by the completer before completion has finished"""
            if (sym.`is`(Touched)): Nil else: sym.info.typeParams

        open def decls: Scope = myDecls

        open def sourceModule(using Context): Symbol =
            initialize(mySourceModule, mySourceModule := _, local:
                fn = mySourceModuleFn
                if fn `eq` None: NoSymbol else: fn(ctx)
            )

        open def moduleClass(using Context): Symbol =
            initialize(myModuleClass, myModuleClass := _, local:
                fn = myModuleClassFn
                if fn `eq` None: NoSymbol else: fn(ctx)
            )

        open def withDecls(decls: Scope): {self} =
            myDecls := decls
            self

        open def withSourceModule(sourceModuleFn: Context ?=> Symbol): {self} =
            mySourceModuleFn := (c => sourceModuleFn(using c))
            self

        open def withModuleClass(moduleClassFn: Context ?=> Symbol): {self} =
            myModuleClassFn := (c => moduleClassFn(using c))
            self

        override open def toString: String = getClass.toString

        open def needsCompletion(symd: SymDenotation)(using Context): Boolean = True
        """ A hook that is called before trying to complete a symbol with its
            associated cycle detection via the Touched flag. This is overridden
            for Type definitions in Namer, where we make sure that owners are
            completed before nested types.
        """

    trait TypeParamsCompleter extends LazyType:
        """ A subtrait of LazyTypes where completerTypeParams yields a List[TypeSymbol], which
            should be completed independently of the info.
        """
        override open def completerTypeParams(sym: Symbol)(using Context): List[TypeSymbol] =
            unsupported("completerTypeParams")
        # should be abstract, but Scala-2 will then compute the wrong type for it

    trait NoCompleter extends LazyType:
        """ A missing completer"""
        open def complete(denot: SymDenotation)(using Context): Unit = unsupported("complete")

    @sharable object NoCompleter extends NoCompleter

    open class ModuleCompleter(_moduleClass: ClassSymbol) extends LazyType:
        """ A lazy type for modules that points to the module class.
            Needed so that `moduleClass` works before completion.
            Completion of modules is always completion of the underlying
            module class, followed by copying the relevant fields to the module.
        """
        override open def moduleClass(using Context): ClassSymbol = _moduleClass

        open def complete(denot: SymDenotation)(using Context): Unit =
            val `from` = moduleClass.denot.asClass
            denot.setFlag(`from`.flags.toTermFlags & RetainedModuleValFlags)
            denot.annotations := `from`.annotations `filter` (_.appliesToModule)
            # !!! ^^^ needs to be revised later. The problem is that annotations might
            # only apply to the module but not to the module class. The right solution
            # is to have the module class completer set the annotations of both the
            # class and the module.
            denot.info := moduleClass.typeRef
            denot.setPrivateWithin(`from`.privateWithin)

    open class StubInfo() extends LazyType:
        """ A completer for missing references"""
        open def initializeToDefaults(denot: SymDenotation, errMsg: Message)(using Context): Unit =
            denot.info :=
                match denot:
                case (denot: ClassDenotation): ClassInfo(denot.owner.thisType, denot.classSymbol, Nil, EmptyScope)
                case _: ErrorType(errMsg)
            denot.setPrivateWithin(NoSymbol)

        open def complete(denot: SymDenotation)(using Context): Unit =
            sym = denot.symbol
            errMsg = BadSymbolicReference(denot)
            report.error(errMsg, sym.srcPos)
            if (ctx.debug): raise new scala.Error
            initializeToDefaults(denot, errMsg)

    # ---- Caches for inherited info -----------------------------------------

    trait InheritedCache:
        """ Base trait for caches that keep info dependent on inherited classes"""
        def isValid(using Context): Boolean
        """ Is the cache valid in current period?"""

        def isValidAt(phase: Phase)(using Context): Boolean
        """ is the cache valid in current run at given phase?"""

        def invalidate(): Unit
        """ Render invalid this cache and all caches that depend on it"""

    trait MemberNames extends InheritedCache:
        """ A cache for sets of member names, indexed by a NameFilter"""
        def apply(keepOnly: NameFilter, clsd: ClassDenotation)(using onBehalf: MemberNames, ctx: Context): Set[Name]

    object MemberNames:
        witness val `None`: MemberNames =
            class _anonymous_ extends InvalidCache, MemberNames:
                def apply(keepOnly: NameFilter, clsd: ClassDenotation)(using onBehalf: MemberNames, ctx: Context) =
                    ???

            _anonymous_()

        def newCache()(using Context): MemberNames = new MemberNamesImpl(ctx.period)

    trait BaseData extends InheritedCache:
        """ A cache for baseclasses, as a sequence in linearization order and as a set that
            can be queried efficiently for containment.
        """
        def apply(clsd: ClassDenotation)(using onBehalf: BaseData, ctx: Context): (List[ClassSymbol], BaseClassSet)
        def signalProvisional(): Unit

    object BaseData:
        witness val `None`: BaseData =
            class _anonymous_ extends InvalidCache, BaseData:
                def apply(clsd: ClassDenotation)(using onBehalf: BaseData, ctx: Context) = ???
                def signalProvisional() = ()

            _anonymous_()

        def newCache()(using Context): BaseData = new BaseDataImpl(ctx.period)

    private abstract class InheritedCacheImpl(val createdAt: Period) extends InheritedCache:
        #[protected]# def sameGroup(p1: Phase, p2: Phase): Boolean
        private var dependent: WeakHashMap[InheritedCache, Unit] | Null := None
        private var checkedPeriod: Period := Nowhere

        #[protected]# def invalidateDependents() =
            if (dependent != None):
                it = dependent.nn.keySet.iterator()
                while (it.hasNext()): it.next().invalidate()
            dependent := None

        #[protected]# def addDependent(dep: InheritedCache): Unit =
            if (dependent == None): dependent := new WeakHashMap
            dependent.nn.put(dep, ())

        def isValidAt(phase: Phase)(using Context) =
            checkedPeriod == ctx.period or createdAt.runId == ctx.runId and createdAt.lastPhaseId < unfusedPhases.length and sameGroup(unfusedPhases(createdAt.lastPhaseId), phase) and:
                checkedPeriod := ctx.period
                True

    private class InvalidCache extends InheritedCache:
        def isValid(using Context) = False
        def isValidAt(phase: Phase)(using Context) = False
        def invalidate(): Unit = ()

    private class MemberNamesImpl(createdAt: Period) extends InheritedCacheImpl(createdAt), MemberNames:
        private var cache: SimpleIdentityMap[NameFilter, Set[Name]] | Null := SimpleIdentityMap.empty
        def isValid(using Context): Boolean = cache != None and isValidAt(ctx.phase)
        private var locked := False

        def invalidate(): Unit =
            """ Computing parent member names might force parents, which could invalidate
                the cache itself. In that case we should cancel invalidation and
                proceed as usual. However, all cache entries should be cleared.
            """
            if (cache != None):
                if (locked): cache := SimpleIdentityMap.empty
                else:
                    cache := None
                    invalidateDependents()

        def apply(keepOnly: NameFilter, clsd: ClassDenotation)(using onBehalf: MemberNames, ctx: Context) =
            assert(isValid)
            cached = cache.nn(keepOnly)
            try:
                if (cached != None): cached
                else:
                    locked := True

                    computed =
                        try: clsd.computeMemberNames(keepOnly)(using self, ctx)
                        finally: locked := False

                    cache := cache.nn.updated(keepOnly, computed)
                    computed
            finally: addDependent(onBehalf)

        def sameGroup(p1: Phase, p2: Phase) = p1.sameMembersStartId == p2.sameMembersStartId

    private class BaseDataImpl(createdAt: Period) extends InheritedCacheImpl(createdAt), BaseData:
        private var cache: (List[ClassSymbol], BaseClassSet) | Null := None
        private var valid := True
        private var locked := False
        private var provisional := False
        def isValid(using Context): Boolean = valid and createdAt.runId == ctx.runId

        # Note: We rely on the fact that whenever base types of classes change,
        # the affected classes will get new denotations with new basedata caches.
        # So basedata caches can become invalid only if the run changes.

        def invalidate(): Unit =
            if (valid and not locked):
                cache := None
                valid := False
                invalidateDependents()

        def signalProvisional() = provisional := True

        def apply(clsd: ClassDenotation)(using onBehalf: BaseData, ctx: Context): (List[ClassSymbol], BaseClassSet) =
            assert(isValid)
            CyclicReference.trace("compute the base classes of ", clsd.symbol):
                match cache:
                case None:
                    if (locked): raise CyclicReference(clsd)
                    locked := True
                    provisional := False

                    computed =
                        try: clsd.computeBaseData(using self, ctx)
                        finally: locked := False

                    if (not provisional): cache := computed else: onBehalf.signalProvisional()
                    computed
                case mc: mc

        def sameGroup(p1: Phase, p2: Phase) = p1.sameParentsStartId == p2.sameParentsStartId

    open class BaseClassSet(classes: List[ClassSymbol]) extends AnyVal:
        open def length: Int = classes.length

        open def contains(sym: Symbol, limit: Int): Boolean =
            @tailrec def recur(sym: Symbol, lst: List[ClassSymbol], limit: Int): Boolean =
                if limit == -1: #[ < -1 means no limit -- no need to fetch the length of the list ]# False
                else:
                    match lst:
                    case hd :: tl if hd.id == sym.id: True
                    case _ :: tl: recur(sym, tl, limit - 1)
                    case _: False

            recur(sym, classes, limit)

        open def contains(sym: Symbol): Boolean = contains(sym, -2)

    private class BaseDataBuilder:
        """ A class to combine base data from parent types"""
        private var classes: List[ClassSymbol] := Nil
        private var length := 0

        def addAll(bcs: List[ClassSymbol]): {self} =
            match bcs:
            case bc :: bcs1:
                addAll(bcs1)
                if (not new BaseClassSet(classes).contains(bc)):
                    classes := bc :: classes
                    length += 1
            case nil: ()
            self

        def baseClassSet: BaseClassSet = new BaseClassSet(classes)
        def baseClasses: List[ClassSymbol] = classes

    private val packageTypeName = ModuleClassName(nme.PACKAGE).toTypeName
    @sharable private var indent := 0  # for completions printing
