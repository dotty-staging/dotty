# package dotty.tools
# package dotc
# package typer
from .core import *
from .core.TypeErrors import CyclicReference
from .ast import *
from .ast.Desugar import desugar
from .Trees import *
from .StdNames import *
from .Scopes import *
from .Denotations import *
from .NamerOps import *
from .ContextOps import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .SymDenotations import *
from .Names import *
from .NameOps import *
from .Flags import *
from .Decorators import *
from .Comments import *, witness *
from .NameKinds import DefaultGetterName, ModuleClassName
from .ProtoTypes import *
from .util.Spans import *
from .util import Property
from .collection import mutable
from .mutable import ListBuffer
from .tpd import tpes
from .Variances import alwaysInvariant
from .config import Config, Feature, MigrationVersion
from .config.Printers import typr
from .inlines import Inlines, PrepareInlineable
from .parsing.JavaParsers import JavaParser
from .parsing.Parsers import Parser
from .Annotations import *
from .Inferencing import *
from .Nullables import *
from .transform.ValueClasses import *
from .TypeErasure import erasure
from .reporting import *
from .reporting.messages import AlreadyDefined, CyclicInheritance, ExtendFinalClass, IllegalIdentifier, PkgDuplicateSymbol, UnableToExtendSealedClass, UnknownNamedEnclosingClassOrObject
from .config.Feature import sourceVersion, modularity
from .config.SourceVersion import *
from .rewrites.Rewrites import patch
from .magic.reportingOverlay.messages import UnableToExtendNonOpenClass
from scala.compiletime import uninitialized

open class Namer:
    """ This class creates symbols from definitions and imports and gives them
        lazy types.

        Timeline:

        During enter, trees are expanded as necessary, populating the expandedTree map.
        Symbols are created, and the symOfTree map is set up.

        Symbol completion causes some trees to be already typechecked and typedTree
        entries are created to associate the typed trees with the untyped expanded originals.

        During typer, original trees are first expanded using expandedTree. For each
        expanded member definition or import we extract and remove the corresponding symbol
        from the symOfTree map and complete it. We then consult the typedTree map to see
        whether a typed tree exists already. If yes, the typed tree is returned as result.
        Otherwise, we proceed with regular type checking.

        The scheme is designed to allow sharing of nodes, as long as each duplicate appears
        in a different method.
    """
    val self: Typer
    private val typer: {self} = self
    from .untpd import *
    open val TypedAhead: Property.Key[tpd.Tree] = new Property.Key
    open val ExpandedTree: Property.Key[untpd.Tree] = new Property.Key
    open val ExportForwarders: Property.Key[List[tpd.MemberDef]] = new Property.Key
    open val ParentRefinements: Property.Key[List[Symbol]] = new Property.Key
    open val SymOfTree: Property.Key[Symbol] = new Property.Key
    open val AttachedDeriver: Property.Key[Deriver] = new Property.Key

    # was `val Deriver`, but that gave shadowing problems with constructor proxies

    #[* A partial map from unexpanded member and pattern defs and to their expansions.
     *  Populated during enterSyms, emptied during typer.
    ]#
    #lazy val expandedTree = mutable.Map.empty[DefTree, Tree]
    #[{
      override def default(tree: DefTree) = tree // can't have defaults on HashMaps :-(
    }]#

    #[* A map from expanded MemberDef, PatDef or Import trees to their symbols.
     *  Populated during enterSyms, emptied at the point a typed tree
     *  with the same symbol is created (this can be when the symbol is completed
     *  or at the latest when the tree is typechecked.
    ]#
    #lazy val symOfTree = mutable.Map.empty[Tree, Symbol]

    #[* A map from expanded trees to their typed versions.
     *  Populated when trees are typechecked during completion (using method typedAhead).
    ]#
    # lazy val typedTree = mutable.Map.empty[Tree, tpd.Tree]

    open lazy val nestedTyper: mutable.Map[Symbol, Typer] = mutable.Map.empty
    """ A map from method symbols to nested typers.
        Populated when methods are completed. Emptied when they are typechecked.
        The nested typer contains new versions of the four maps above including this
        one, so that trees that are shared between different DefDefs can be independently
        used as indices. It also contains a scope that contains nested parameters.
    """

    private var lateCompile := False
    """ We are entering symbols coming from a SourceLoader"""

    open def symbolOfTree(tree: Tree)(using Context): Symbol =
        """ The symbol of the given expanded tree."""
        xtree = expanded(tree)
        match xtree.getAttachment(TypedAhead):
        case Some(ttree): ttree.symbol
        case none:
            match xtree.getAttachment(SymOfTree):
            case Some(sym): sym
            case _: raise IllegalArgumentException(i"{xtree} does not have a symbol")

    open def hasDefinedSymbol(tree: Tree)(using Context): Boolean =
        xtree = expanded(tree)
        xtree.hasAttachment(TypedAhead) or xtree.hasAttachment(SymOfTree)

    open def enclosingClassNamed(name: TypeName, span: Span)(using Context): Symbol =
        """ The enclosing class with given name; error if none exists"""
        if (name.isEmpty): NoSymbol
        else:
            cls = ctx.owner.enclosingClassNamed(name)
            if (not cls.exists): report.error(UnknownNamedEnclosingClassOrObject(name), ctx.source.atSpan(span))
            cls

    open def recordSym(sym: Symbol, tree: Tree)(using Context): Symbol =
        """ Record `sym` as the symbol defined by `tree`"""
        for refs in tree.removeAttachment(References):
            for ref in refs: ref.watching(sym)
        tree.pushAttachment(SymOfTree, sym)
        sym

    open def checkNoConflict(name: Name, span: Span)(using Context): Name =
        """ Check that a new definition with given name and privacy status
            in current context would not conflict with existing currently
            compiled definitions.
            The logic here is very subtle and fragile due to the fact that
            we are not allowed to force anything.
        """
        owner = ctx.owner
        var conflictsDetected := False

        def conflict(conflicting: Symbol) =
            other =
                if conflicting.`is`(PhantomSymbol): conflicting.companionClass.orElse(conflicting) else: conflicting

            report.error(AlreadyDefined(name, owner, other), ctx.source.atSpan(span))
            conflictsDetected := True

        def checkNoConflictIn(owner: Symbol) =
            preExisting = owner.unforcedDecls.lookup(name)
            # isDefinedInCurrentRun does not work correctly for package objects, because
            # package objects are updated to the new run earlier than normal classes, everytime
            # some member of the enclosing package is accessed. Therefore, we use another
            # test: conflict if package objects have the same name but come from different
            # sources. See i9252.
            if (preExisting.isDefinedInCurrentRun or preExisting.lastKnownDenotation.`is`(Package)) and (not preExisting.lastKnownDenotation.`is`(Private) or preExisting.owner.`is`(Package)) and (not preExisting.lastKnownDenotation.isPackageObject or preExisting.associatedFile != ctx.source.file):
                conflict(preExisting)

        def pkgObjs(pkg: Symbol) = pkg.denot.asInstanceOf[PackageClassDenotation].packageObjs.map(_.symbol)
        if owner.`is`(PackageClass):
            checkNoConflictIn(owner)
            for pkgObj in pkgObjs(owner): checkNoConflictIn(pkgObj)
        else:
            def preExisting = ctx.effectiveScope.lookup(name)
            if (not owner.isClass or name.isTypeName) and preExisting.exists: conflict(preExisting)
            else if owner.isPackageObject and name != nme.CONSTRUCTOR:
                checkNoConflictIn(owner.owner)
                for pkgObj in pkgObjs(owner.owner):
                    if pkgObj != owner: checkNoConflictIn(pkgObj)
        if conflictsDetected: name.freshened else: name
    end checkNoConflict

    open def checkDefName(name: Name, tree: Tree, flags: FlagSet)(using Context): Unit =
        isModule = name.`is`(ModuleClassName)

        # nme.raw.DOLLAR or $$, avoiding toString and toSimpleName but incurring toTermName
        # also matches "a" since it cannot contain "$"
        inline def isDollars =
            name.toTermName.matchWith:
                case (simple: SimpleName):
                    simple.length == 1 or simple.length == 2 and simple.endsWith(str.EXPAND_SEPARATOR)
                case _:
                    isModule and:
                        simple = name.toSimpleName
                        simple.length == 2 and simple.endsWith(str.EXPAND_SEPARATOR)

        # Desugaring of objects / enum cases can drop the Backquoted attachment, so also
        # treat names that are already enclosed in backticks in the source as exempt.
        # After atNameSpan, span.point is either on the opening backtick (e.g. comma enum
        # cases) or just after it (most other defs).
        def alreadyBackquotedInSource: Boolean =
            span = tree.span
            if not span.exists or span.isSynthetic: False
            else:
                content = tree.source.textContent()
                point = span.point
                content.length > point and (content(point) == c'`' or point > 0 and content(point - 1) == c'`')

        def exempt =  # check the case param not the accessor
            isBackquoted(tree) or alreadyBackquotedInSource or tree.span.isSynthetic or flags.isOneOf(Synthetic | Accessor | CaseAccessor) or flags.`is`(Param) and ctx.owner.`is`(Synthetic)
            or isDollars

        # no point in warning about $ in Java, there are no backticks to insert nor other ways to suppress such a warning
        if not flags.`is`(JavaDefined) and not exempt and (isModule or not name.toTermName.isInstanceOf[DerivedName]):
            simple = name.toSimpleName
            max = if isModule: simple.length - 1 else: simple.length
            last = simple.lastIndexOf(c'$', start = max - 1)
            if last >= 0:
                start = tree.span.point
                errPos = tree.srcPos.sourcePos.withSpan(Span(start, start + max, start))
                if MigrationVersion.IdentifierDollars.needsPatch:
                    patch(errPos.sourcePos.source, errPos.span.startPos, "`")
                    patch(errPos.sourcePos.source, errPos.span.endPos, "`")
                report.errorOrMigrationWarning(IllegalIdentifier(name), errPos, MigrationVersion.IdentifierDollars)

    open def createSymbol(tree: Tree)(using Context): Symbol =
        """ If this tree is a member def or an import, create a symbol of it
            and store in symOfTree map.
        """
        def privateWithinClass(mods: Modifiers) = enclosingClassNamed(mods.privateWithin, tree.span)

        def checkFlags(flags: FlagSet) =
            """ Check that flags are OK for symbol. This is done early to avoid
                catastrophic failure when we create a TermSymbol with TypeFlags, or vice versa.
                A more complete check is done in checkWellFormed.
                Also, speculatively add a Local flag to private members that can be Local if
                referred to exclusively from their owner's this-type. The Local flag is retracted in
                `isAccessibleFrom` if the access not from such a this-type.
            """
            if (flags.isEmpty): flags
            else:
                val (ok, adapted, kind) =
                    match tree:
                    case (tree: TypeDef): (flags.isTypeFlags, flags.toTypeFlags, "type")
                    case _: (flags.isTermFlags, flags.toTermFlags, "value")

                def canBeLocal =
                    match tree:
                    case (tree: MemberDef): SymDenotations.canBeLocal(tree.name, flags)
                    case _: False

                if not ok:
                    report.error(em"modifier(s) `{flags.flagsString}` incompatible with {kind} definition", tree.srcPos)
                if adapted.`is`(Private) and canBeLocal: adapted | Local else: adapted

        def adjustIfModule(completer: LazyType, tree: MemberDef) =
            """ Add moduleClass/sourceModule to completer if it is for a module val or class"""
            if (tree.mods.`is`(Module)): adjustModuleCompleter(completer, tree.name) else: completer

        typr.println(i"creating symbol for {tree} in {ctx.mode}")

        def createOrRefine[S <: Symbol](tree: MemberDef, name: Name, flags: FlagSet, owner: Symbol, infoFn: S => Type, symFn: (FlagSet, S => Type, Symbol) => S): Symbol =
            """ Create new symbol or redefine existing symbol under lateCompile."""
            prev = if (lateCompile and ctx.owner.`is`(Package)): ctx.effectiveScope.lookup(name) else: NoSymbol
            var flags1 := flags
            if name.isTypeName:
                if Feature.ccEnabled: flags1 |= CaptureChecked
                if Feature.magicEnabled: flags1 |= Magic
            var privateWithin := privateWithinClass(tree.mods)
            effectiveOwner = owner.skipWeakOwner
            if (flags.`is`(Private) and effectiveOwner.`is`(Package)):
                # If effective owner is a package p, widen private to private[p]
                flags1 := flags1 &~ PrivateLocal
                privateWithin := effectiveOwner

            sym =
                if (prev.exists):
                    prev.flags := flags1
                    prev.info := infoFn(prev.asInstanceOf[S])
                    prev.setPrivateWithin(privateWithin)
                    prev
                else: symFn(flags1, infoFn, privateWithin)

            recordSym(sym, tree)

        match tree:
        case (tree: TypeDef) if tree.isClassDef:
            var flags := checkFlags(tree.mods.flags)
            if Feature.shouldBehaveAsScala2: flags |= Scala2x
            name = checkNoConflict(tree.name, tree.span).asTypeName
            if name == tree.name: checkDefName(name, tree, flags)

            cls =
                createOrRefine[ClassSymbol](
                    tree,
                    name,
                    flags,
                    ctx.owner,
                    cls => adjustIfModule(new ClassCompleter(cls, tree)(ctx), tree),
                    newClassSymbol(ctx.owner, name, _, _, _, tree.nameSpan, ctx.compilationUnit.info)
                )

            cls.completer.asInstanceOf[ClassCompleter].init()
            cls
        case (tree: MemberDef):
            var flags := checkFlags(tree.mods.flags)
            name = checkNoConflict(tree.name, tree.span)
            if name == tree.name: checkDefName(name, tree, flags)
            match tree:
            case (tree: ValOrDefDef):
                if tree.isInstanceOf[ValDef] and not flags.`is`(Param) and name.endsWith("_="):
                    report.error("Names of vals or vars may not end in `_=`", tree.namePos)
                if tree.unforcedRhs == EmptyTree and not flags.isOneOf(TermParamOrAccessor) and not tree.name.isConstructorName:
                    flags |= Deferred
                if (tree.isInstanceOf[DefDef]): flags |= Method
                else if flags.isAllOf(EnumValue) and ctx.owner.isStaticOwner: flags |= JavaStatic
            case (tree: TypeDef):
                def analyzeRHS(rhs: Tree): Unit =
                    match rhs:
                    case (_: TypeBoundsTree): flags |= Deferred
                    case LambdaTypeTree(_, body): analyzeRHS(body)
                    case _: if rhs.isEmpty or flags.`is`(Opaque): flags |= Deferred

                if flags.`is`(Param): tree.rhs else: analyzeRHS(tree.rhs)
            # to complete a constructor, move one context further out -- this
            # is the context enclosing the class. Note that the context in which a
            # constructor is recorded and the context in which it is completed are
            # different: The former must have the class as owner (because the
            # constructor is owned by the class), the latter must not (because
            # constructor parameters are interpreted as if they are outside the class).
            # Don't do this for Java constructors because they need to see the import
            # of the companion object, and it is not necessary for them because they
            # have no implementation.
            cctx = if (tree.name == nme.CONSTRUCTOR and not flags.`is`(JavaDefined)): ctx.outer else: ctx

            completer =
                match tree:
                case (tree: TypeDef): TypeDefCompleter(tree)(cctx)
                case _: Completer(tree)(cctx)

            info = adjustIfModule(completer, tree)
            createOrRefine[Symbol](
                tree,
                name,
                flags,
                ctx.owner,
                _ => info,
                (fs, _, pwithin) => newSymbol(ctx.owner, name, fs, info, pwithin, tree.nameSpan)
            )
        case (tree: Import): recordSym(importSymbol(tree), tree)
        case _: NoSymbol

    private def importSymbol(imp: Import)(using Context): Symbol =
        newImportSymbol(ctx.owner, Completer(imp)(ctx), imp.span)

    open def enterSymbol(sym: Symbol)(using Context): Unit =
        """ If `sym` exists, enter it in effective scope. Check that
            package members are not entered twice in the same run.
        """
        # We do not enter Scala 2 macros defined in Scala 3 as they have an equivalent Scala 3 inline method.
        if sym.exists and not sym.isScala2MacroInScala3:
            typr.println(s"entered: {sym} in {ctx.owner}")
            ctx.enter(sym)

    private def createPackageSymbol(pid: RefTree)(using Context): Symbol =
        """ Create package if it does not yet exist."""
        pkgOwner =
            match pid:
            case Ident(_): if (ctx.owner `eq` defn.EmptyPackageClass): defn.RootClass else: ctx.owner
            case Select(qual: RefTree, _): createPackageSymbol(qual).moduleClass

        existing = pkgOwner.info.decls.lookup(pid.name)
        if (existing.`is`(Package) and (pkgOwner `eq` existing.owner)):
            match existing.moduleClass.denot:
            case (d: PackageClassDenotation):
                # Remove existing members coming from a previous compilation of this file,
                # they are obsolete.
                d.unlinkFromFile(ctx.source.path)
            case _: ()
            existing
        else:
            existingType = pkgOwner.info.decls.lookup(pid.name.toTypeName)
            """ If there's already an existing type, then the package is a dup of this type"""

            if (existingType.exists):
                report.error(PkgDuplicateSymbol(existingType), pid.srcPos)
                newCompletePackageSymbol(pkgOwner, (pid.name ++ "$_error_").toTermName).entered
            else:
                pname = pid.name.asTermName
                checkDefName(pname, pid, EmptyFlags)
                newCompletePackageSymbol(pkgOwner, pname).entered

    open def expand(tree: Tree)(using Context): Unit =
        """ Expand tree and store in `expandedTree`"""
        def record(expanded: Tree) =
            if (expanded `ne` tree):
                typr.println(i"Expansion: {tree} expands to {expanded}")
                tree.pushAttachment(ExpandedTree, expanded)

        match tree:
        case (tree: DefTree): record(desugar.defTree(preprocessDef(tree)))
        case (tree: PackageDef): record(desugar.packageDef(tree))
        case (tree: ExtMethods): record(desugar.extMethods(tree))
        case _: ()

    open def preprocessDef(tree: DefTree)(using Context): Tree = tree
    """ To be overridden in MagicTyper"""

    open def expanded(tree: Tree)(using Context): Tree =
        """ The expanded version of this tree, or tree itself if not expanded"""
        match tree:
        case (_: DefTree) | (_: PackageDef) | (_: ExtMethods): tree.attachmentOrElse(ExpandedTree, tree)
        case _: tree

    open def invalidateCompanions(pkg: Symbol, xstats: List[untpd.Tree])(using Context): Unit =
        """ For all class definitions `stat` in `xstats`: If the companion class is
           not also defined in `xstats`, invalidate it by setting its info to
           NoType.
        """
        definedNames =
            xstats.collect:
                case (stat: NameTree): stat.name

        def invalidate(name: TypeName) =
            if (not (definedNames `contains` name)):
                member = pkg.info.decl(name).asSymDenotation
                if (member.isClass and not (member.`is`(Package))): member.markAbsent()

        xstats.foreach:
            case (stat: TypeDef) if stat.isClassDef: invalidate(stat.name.moduleClassName)
            case _: ()

    open def index(stat: Tree)(using Context): Context =
        """ Expand tree and create top-level symbols for statement and enter them into symbol table"""
        expand(stat)
        indexExpanded(stat)

    open def indexExpanded(origStat: Tree)(using Context): Context =
        """ Create top-level symbols for all statements in the expansion of this statement and
            enter them into symbol table
        """
        def recur(stat: Tree): Context =
            match stat:
            case (pcl: PackageDef):
                pkg = createPackageSymbol(pcl.pid)
                index(pcl.stats)(using ctx.packageContext(pcl, pkg))
                invalidateCompanions(pkg, Trees.flatten(pcl.stats `map` expanded))
                setDocstring(pkg, stat)
                ctx
            case (imp: Import): ctx.importContext(imp, createSymbol(imp))
            case (mdef: DefTree):
                sym = createSymbol(mdef)
                enterSymbol(sym)
                setDocstring(sym, origStat)
                addEnumConstants(mdef, sym)
                match mdef:
                case (tdef: TypeDef) if ctx.owner.isClass:
                    for case WitnessNamesAnnot(witnessNames) in tdef.mods.annotations:
                        addContextBoundCompanionFor(symbolOfTree(tdef), witnessNames, Nil)
                case _: ()
                ctx
            case (stats: Thicket):
                stats.toList.foreach(recur)
                ctx
            case _: ctx

        recur(expanded(origStat))

    open def isEnumConstant(vd: ValDef)(using Context): Boolean =
        """ Determines whether this field holds an enum constant."""
        vd.mods.isAllOf(JavaEnumValue)

    open def ensureFirstIsClass(cls: ClassSymbol, parents: List[Type])(using Context): List[Type] =
        """ Ensure that the first type in a list of parent types Ps points to a non-trait class.
            If that's not already the case, add one. The added class type CT is determined as follows.
            First, let C be the unique class such that
            - there is a parent P_i such that P_i derives from C, and
            - for every class D: If some parent P_j, j <= i derives from D, then C derives from D.
            Then, let CT be the smallest type which
            - has C as its class symbol, and
            - for all parents P_i: If P_i derives from C then P_i <:< CT.

           Tweak: It could be that at the point where the method is called, some superclass
           is still missing its parents. Parents are set to Nil when completion starts and are
           set to the actual parents later. If a superclass completes a subclass in one
           of its parents, the parents of the superclass or some intervening class might
           not yet be set. This situation can be detected by asking for the baseType of Any -
           if that type does not exist, one of the base classes of this class misses its parents.
           If this situation arises, the computation of the superclass might be imprecise.
           For instance, in i12722.scala, the superclass of `IPersonalCoinOps` is computed
           as `Object`, where `JsObject` would be correct. The problem cannot be solved locally,
           but we detect the situaton and mark the superclass with a `@ProvisionalSuperClass`
           annotation in this case. When typechecking the class, we then run ensureFirstIsClass
           again and possibly improve the computed super class.
           An alternatiev fix would compute superclasses at typer instead at completion. But
           that breaks too many invariants. For instance, we rely on correct @Child annotations
           after completion, and these in turn need the superclass.
        """
        def realClassParent(sym: Symbol): ClassSymbol =
            if not sym.isClass: defn.ObjectClass
            else if not sym.`is`(Trait): sym.asClass
            else:
                match sym.info.parents:
                case parentRef :: _: realClassParent(parentRef.typeSymbol)
                case nil: defn.ObjectClass

        def improve(candidate: ClassSymbol, parent: Type): ClassSymbol =
            pcls = realClassParent(parent.classSymbol)
            if pcls.derivesFrom(candidate): pcls else: candidate

        match parents:
        case p :: _ if p.classSymbol.isRealClass: parents
        case _:
            pcls = parents.foldLeft(defn.ObjectClass)(improve)
            typr.println(i"ensure first is class {parents}%, % --> {parents.map(_.baseType(pcls))}%, %")
            bases = parents.map(_.baseType(pcls))
            var first := TypeComparer.glb(defn.ObjectType :: bases)
            isProvisional = parents.exists(not _.baseType(defn.AnyClass).exists)
            if isProvisional:
                typr.println(i"provisional superclass {first} for {cls}")
                first := AnnotatedType(first, Annotation(defn.ProvisionalSuperClassAnnot, cls.span))
            checkFeasibleParent(first, cls.srcPos, i" in inferred superclass {first}") :: parents
    end ensureFirstIsClass

    def addChild(cls: Symbol, child: Symbol)(using Context): Unit =
        """ Add child annotation for `child` to annotations of `cls`. The annotation
            is added at the correct insertion point, so that Child annotations appear
            in reverse order of their start positions.
            @pre `child` must have a position.
        """
        childStart = if (child.span.exists): child.span.start else: -1
        # A Child annotation that is currently being forced cannot be safely
        # inspected here (forcing it again would trigger an assertion in
        # `LazyAnnotation.tree`). This can happen when adding a child causes
        # completion of another class that itself needs to be added as a child of
        # the same parent (see tests/pos-special/i24719). In that case, fall back
        # to just prepending the new Child annotation.
        def isReady(ann: Annotation): Boolean = ann.symbol == defn.ChildAnnot and not ann.isEvaluating

        def insertInto(annots: List[Annotation]): List[Annotation] =
            match annots.find(isReady):
            case Some(Annotation.NonStaleChild(other)) if other.span.exists and childStart <= other.span.start:  # can happen if a class has several inaccessible children
                if (child == other): annots
                else:
                    assert(
                        childStart != other.span.start or child.source != other.source,
                        i"duplicate child annotation {child} / {other}"
                    )
                    val (prefix, otherAnnot :: rest) = (annots.span(ann => not isReady(ann)): @unchecked)
                    prefix ::: otherAnnot :: insertInto(rest)
            case _: Annotation.Child(child, cls.span.startPos) :: annots

        cls.annotations := insertInto(cls.annotations)

    open def addEnumConstants(mdef: DefTree, sym: Symbol)(using Context): Unit =
        """ Add java enum constants"""
        match mdef:
        case (vdef: ValDef) if (isEnumConstant(vdef)):
            enumClass = sym.owner.linkedClass
            if (not enumClass.`is`(Sealed)): enumClass.setFlag(Flags.AbstractSealed)
            addChild(enumClass, sym)
        case _: ()

    open def setDocstring(sym: Symbol, tree: Tree)(using Context): Unit =
        match tree:
        case (t: MemberDef) if t.rawComment.isDefined: ctx.docCtx.foreach(_.addDocstring(sym, t.rawComment))
        case (t: ExtMethods):
            for meth in t.methods.find(_.span.point == sym.span.point): setDocstring(sym, meth)
        case _: ()

    open def index(stats: List[Tree])(using Context): Context =
        """ Create top-level symbols for statements and enter them into symbol table
            @return A context that reflects all imports in `stats`.
        """
        # module name -> (stat, moduleCls | moduleVal)
        moduleClsDef = mutable.Map.empty[TypeName, (Tree, TypeDef)]
        moduleValDef = mutable.Map.empty[TermName, (Tree, ValDef)]

        def removeInExpanded(mdef: Tree, tree: Tree): Unit =
            """ Remove the subtree `tree` from the expanded tree of `mdef`"""
            val Thicket(trees) = (expanded(mdef): @unchecked)
            mdef.putAttachment(ExpandedTree, Thicket(trees.filter(_ != tree)))

        def transferReferences(`from`: ValDef, to: ValDef): Unit =
            """ Transfer all references to `from` to `to`"""
            for ref in `from`.removeAttachment(References).getOrElse(Nil): ref.watching(to)

        def mergeModuleClass(mdef: Tree, modCls: TypeDef, fromCls: TypeDef): TypeDef =
            """ Merge the module class `modCls` in the expanded tree of `mdef` with the
                body and derived clause of the synthetic module class `fromCls`.
            """
            var res: TypeDef | Null := None
            val Thicket(trees) = (expanded(mdef): @unchecked)

            merged =
                trees.map: tree =>
                    if (tree == modCls):
                        fromTempl = fromCls.rhs.asInstanceOf[Template]
                        modTempl = modCls.rhs.asInstanceOf[Template]

                        r =
                            cpy.TypeDef(modCls)(rhs = cpy.Template(modTempl)(
                                derived = if (fromTempl.derived.nonEmpty): fromTempl.derived else: modTempl.derived,
                                body =
                                    fromTempl.body.filter:
                                        case (stat: DefDef): stat.name != nme.toString_
                                        # toString should only be generated if explicit companion is missing
                                        case _: True
                                    ++ modTempl.body
                            ))

                        if (fromTempl.derived.nonEmpty):
                            if (modTempl.derived.nonEmpty):
                                report.error(em"a class and its companion cannot both have `derives` clauses", mdef.srcPos)
                            r.putAttachment(desugar.DerivingCompanion, fromTempl.srcPos.startPos)
                        res := r
                        r
                    else: tree

            mdef.putAttachment(ExpandedTree, Thicket(merged))
            res.nn

        def mergeIfSynthetic(fromStat: Tree, fromCls: TypeDef, toStat: Tree, toCls: TypeDef): Unit =
            """ Merge `fromCls` of `fromStat` into `toCls` of `toStat`
                if the former is synthetic and the latter not.

                Note:
                  1. `fromStat` and `toStat` could be the same stat
                  2. `fromCls` and `toCls` are necessarily different
            """
            if (fromCls.mods.`is`(Synthetic) and not toCls.mods.`is`(Synthetic)):
                removeInExpanded(fromStat, fromCls)
                mcls = mergeModuleClass(toStat, toCls, fromCls)
                mcls.setMods(toCls.mods)
                moduleClsDef(fromCls.name) := (toStat, mcls)

        def mergeCompanionDefs() =
            """ Merge the definitions of a synthetic companion generated by a case class
                and the real companion, if both exist.
            """
            def valid(mdef: MemberDef): Boolean = mdef.mods.`is`(Module, butNot = Package)
            for stat in stats:
                match expanded(stat):
                case Thicket(trees):
                    #[ companion object always expands to thickets ]# trees.map:
                        case TypeDef(name, impl: Template) as mcls if valid(mcls):
                            match (moduleClsDef.get(name): @unchecked):
                            case Some((stat1, TypeDef(_, impl1: Template) as mcls1)):
                                mergeIfSynthetic(stat, mcls, stat1, mcls1)
                                mergeIfSynthetic(stat1, mcls1, stat, mcls)
                            case `None`: moduleClsDef(name) := (stat, mcls)
                        case ValDef(name, _, _) as vdef if valid(vdef):
                            match moduleValDef.get(name):
                            case Some((stat1, vdef1)):
                                if (vdef.mods.`is`(Synthetic) and not vdef1.mods.`is`(Synthetic)):
                                    transferReferences(vdef, vdef1)
                                    removeInExpanded(stat, vdef)
                                else if (not vdef.mods.`is`(Synthetic) and vdef1.mods.`is`(Synthetic)):
                                    transferReferences(vdef1, vdef)
                                    removeInExpanded(stat1, vdef1)
                                    moduleValDef(name) := (stat, vdef)
                                else: ()
                            # double definition of objects or case classes, handled elsewhere
                            case `None`: moduleValDef(name) := (stat, vdef)
                        case _: ()
                case _: ()

        classDef = mutable.Map.empty[TypeName, TypeDef]
        moduleDef = mutable.Map.empty[TypeName, TypeDef]

        def createCompanionLinks()(using Context): Unit =
            """ Create links between companion object and companion class.
                Populate `moduleDef` and `classDef` as a side effect.
            """
            def updateCache(cdef: TypeDef): Unit =
                if (cdef.isClassDef and not cdef.mods.`is`(Package)):
                    if (cdef.mods.`is`(ModuleClass)): moduleDef(cdef.name) := cdef else: classDef(cdef.name) := cdef

            def createLinks(classTree: TypeDef, moduleTree: TypeDef)(using Context) =
                claz = ctx.effectiveScope.lookup(classTree.name)
                modl = ctx.effectiveScope.lookup(moduleTree.name)
                modl.registerCompanion(claz)
                claz.registerCompanion(modl)

            for stat in stats:
                match expanded(stat):
                case (cdef: TypeDef): updateCache(cdef)
                case Thicket(trees):
                    trees.map:
                        case (cdef: TypeDef): updateCache(cdef)
                        case _: ()
                case _: ()
            for TypeDef(name, _) as cdef in classDef.values:
                match moduleDef.getOrElse(name.moduleClassName, EmptyTree):
                case (t: TypeDef): createLinks(cdef, t)
                case EmptyTree: ()

        def addAbsentCompanions()(using Context): Unit =
            """ If a top-level object or class has no companion in the current run, we
                enter a dummy companion (`denot.isAbsent` returns true) or constructor
                proxy in scope. This ensures that we never use a companion from a previous
                run or from thenclass path. See tests/pos/false-companion for an example
                where this matters.
                Also: We add constructor proxies for classes in some local scope, i.e.
                that are not members of other classes. Constructor proxies for member
                classes are added in addConstructorProxies.
            """
            if ctx.owner.isTerm:
                for case TypeDef(className, _) as cdef in classDef.values:
                    classSym = ctx.effectiveScope.lookup(className)
                    moduleName = className.toTermName
                    if needsConstructorProxies(classSym) and ctx.effectiveScope.lookupEntry(moduleName) == None:
                        enterSymbol(classConstructorCompanion(classSym.asClass))
            else if ctx.owner.`is`(PackageClass):
                for case TypeDef(moduleName, _) as cdef in moduleDef.values:
                    moduleSym = ctx.effectiveScope.lookup(moduleName)
                    if moduleSym.isDefinedInCurrentRun:
                        className = moduleName.stripModuleClassSuffix.toTypeName
                        classSym = ctx.effectiveScope.lookup(className)
                        if not classSym.isDefinedInCurrentRun:
                            absentClassSymbol = newClassSymbol(ctx.owner, className, EmptyFlags, _ => NoType)
                            enterSymbol(absentClassSymbol)
                for case TypeDef(className, _) as cdef in classDef.values:
                    classSym = ctx.effectiveScope.lookup(className.encode)
                    if classSym.isDefinedInCurrentRun:
                        moduleName = className.toTermName
                        companionVals = ctx.effectiveScope.lookupAll(moduleName.encode)
                        if companionVals.isEmpty and needsConstructorProxies(classSym):
                            enterSymbol(classConstructorCompanion(classSym.asClass))
                        else:
                            for moduleSym in companionVals:
                                # by not going through `.lastKnownDenotation` (instead using `.current`),
                                # we guarantee that the `moduleSym` will be brought forward to the current run,
                                # rendering `moduleSym.isDefinedInCurrentRun` as always true.
                                # We want to regenerate the companion instead of bringing it forward,
                                # as even if we are able to bring forward the object symbol,
                                # we might not be able to do the same with its stale module class symbol (see `tests/pos/i20449`)
                                if moduleSym.lastKnownDenotation.`is`(Module) and not moduleSym.isDefinedInCurrentRun:
                                    companion =
                                        if needsConstructorProxies(classSym): classConstructorCompanion(classSym.asClass)
                                        else: newModuleSymbol(ctx.owner, moduleName, EmptyFlags, EmptyFlags, (_, _) => NoType)

                                    enterSymbol(companion)
        end addAbsentCompanions

        def expandTopLevel(stats: List[Tree])(using Context): Unit =
            """ Expand each statement, keeping track of language imports in the context. This is
                necessary since desugaring might depend on language imports.
            """
            match stats:
            case (Import(qual, _) as imp) :: stats1 if untpd.languageImport(qual).isDefined:
                expandTopLevel(stats1)(using ctx.importContext(imp, importSymbol(imp)))
            case stat :: stats1:
                expand(stat)
                expandTopLevel(stats1)
            case Nil: ()

        expandTopLevel(stats)
        mergeCompanionDefs()
        ctxWithStats = stats.foldLeft(ctx)((ctx, stat) => indexExpanded(stat)(using ctx))
        inContext(ctxWithStats):
            createCompanionLinks()
            addAbsentCompanions()
        ctxWithStats

    open def lateEnterUnit(typeCheck: Boolean)(typeCheckCB: (() => Unit) => Unit)(using Context) =
        """ Parse the source and index symbols in the compilation unit's untpdTree
            while asserting the `lateCompile` flag. This will cause any old
            top-level symbol with the same fully qualified name as a newly created
            symbol to be replaced.

            Will call the callback with an implementation of type checking
            That will set the tpdTree and root tree for the compilation unit.
        """
        unit = ctx.compilationUnit

        def lateEnter()(using Context): Context =
            """ Index symbols in unit.untpdTree with lateCompile flag = true"""
            saved = lateCompile
            lateCompile := True
            try: index(unit.untpdTree :: Nil)
            finally:
                lateCompile := saved
                if not typeCheck: ctx.run.advanceLate()

        def lateTypeCheck()(using Context) =
            """ Set the tpdTree and root tree of the compilation unit"""
            try:
                unit.tpdTree := typer.typedExpr(unit.untpdTree)
                phase = new transform.SetRootTree
                phase.run
            finally: if typeCheck: ctx.run.advanceLate()

        unit.untpdTree :=
            if (unit.isJava): new JavaParser(unit.source).parse() else: new Parser(unit.source).parse()
        atPhase(Phases.typerPhase):
            inContext(PrepareInlineable.initContext(ctx)):
                # inline body annotations are set in namer, capturing the current context
                # we need to prepare the context for inlining.
                lateEnter()
                if typeCheck: typeCheckCB(() => lateTypeCheck())
    end lateEnterUnit

    open def importBound(sels: List[untpd.ImportSelector], isGiven: Boolean)(using Context): Type =
        """ The type bound on wildcard imports of an import list, with special values
              Nothing  if no wildcard imports of this kind exist
              Any      if there are unbounded wildcard imports of this kind
        """
        sels.foldLeft(defn.NothingType: Type): (bound, sel) =>
            if sel.isWildcard and sel.isGiven == isGiven:
                if sel.bound.isEmpty: defn.AnyType else: bound | typedAheadType(sel.bound).tpe
            else: bound

    open def missingType(sym: Symbol, modifier: String)(using Context): Unit =
        report.error(em"{modifier}type of implicit definition needs to be given explicitly", sym.srcPos)
        sym.resetFlag(GivenOrImplicit)

    open class Completer(open val original: Tree)(ictx: Context) extends LazyType, SymbolLoaders.SecondCompleter:
        """ The completer of a symbol defined by a member def or import (except ClassSymbols)"""
        #[protected]# open def localContext(owner: Symbol): FreshContext =
            ctx.fresh.setOwner(owner).setTree(original)

        private var myNotNullInfos: List[NotNullInfo] | Null := None
        """ Stores the latest NotNullInfos (updated by `setNotNullInfos`)"""

        witness def creationContext[Dummy_so_its_a_def]: Context =
            """ The context with which this completer was created"""
            if myNotNullInfos == None: ictx else: ictx.withNotNullInfos(myNotNullInfos.nn)

        # make sure testing contexts are not captured by completers
        assert(not ictx.reporter.isInstanceOf[ExploringReporter])
        open def setNotNullInfos(infos: List[NotNullInfo]): Unit = myNotNullInfos := infos

        private var knownTypeSig: Type := NoType
        """ Cache for type signature if computed without forcing annotations
            by `typeSigOnly`
        """

        #[protected]# open def typeSig(sym: Symbol): Type =
            match original:
            case (original: ValDef):
                if (sym.`is`(Module)): moduleValSig(sym)
                else:
                    valOrDefDefSig(original, sym, Nil, identity)(using localContext(sym).setNewScope).suppressIntoIfParam:
                        sym
            case (original: DefDef):
                # For the primary constructor DefDef, it is:
                # * indexed as a part of completing the class, with indexConstructor; and
                # * typed ahead when completing the constructor
                # So we need to make sure to reuse the same local/nested typer.
                typer1 = nestedTyper.getOrElseUpdate(sym, ctx.typer.newLikeThis(ctx.nestingLevel + 1))
                typer1.defDefSig(original, sym, self)(using localContext(sym).setTyper(typer1))
            case (imp: Import):
                try:
                    expr1 = typedImportQualifier(imp, typedAheadExpr(_, _)(using ctx.withOwner(sym)))
                    ImportType(expr1)
                except CyclicReference as ex:
                    typr.println(s"error while completing {imp.expr}")
                    raise ex

        open def indexConstructor(constr: DefDef, sym: Symbol): Unit =
            """ Context setup for indexing the constructor."""
            typer1 = ctx.typer.newLikeThis(ctx.nestingLevel + 1)
            nestedTyper(sym) := typer1
            typer1.indexConstructor(constr, sym)(using localContext(sym).setTyper(typer1))

        override def complete(denot: SymDenotation)(using Context): Unit =
            if (Config.showCompletions and ctx.typerState != creationContext.typerState):
                def levels(c: Context): Int =
                    if (c.typerState `eq` creationContext.typerState): 0
                    else if (c.outer.typerState == c.typerState): levels(c.outer)
                    else: levels(c.outer) + 1

                println(s"!!!completing {denot.symbol.showLocated} in buried typerState, gap = {levels(ctx)}")
            creationRunId = creationContext.runId
            if ctx.runId > creationRunId:
                assert(
                    ctx.mode.`is`(Mode.Interactive),
                    s"completing {denot} in wrong run {ctx.runId}, was created in {creationRunId}"
                )
                denot.info := UnspecifiedErrorType
            else:
                try:
                    completeInCreationContext(denot)
                    if (denot.isCompleted): registerIfChildInCreationContext(denot)
                except CompilationUnit.SuspendException as ex:
                    completer = SuspendCompleter()
                    denot.info := completer
                    completer.complete(denot)

        private var completedTypeParamSyms: List[TypeSymbol] | Null := None
        open def setCompletedTypeParams(tparams: List[TypeSymbol]) = completedTypeParamSyms := tparams

        override open def completerTypeParams(sym: Symbol)(using Context): List[TypeSymbol] =
            match completedTypeParamSyms:
            case None: Nil
            case cpts: cpts

        #[protected]# open def addAnnotations(sym: Symbol): Unit =
            match original:
            case (original: untpd.MemberDef):
                lazy val annotCtx = annotContext(original, sym)
                original.setMods:
                    original.mods.withAnnotations:
                        original.mods.annotations.mapConserve: annotTree =>
                            cls = typedAheadAnnotationClass(annotTree)(using annotCtx)

                            ann =
                                if cls.`is`(JavaDefined): Checking.checkNamedArgumentForJavaAnnotation(annotTree, cls.asClass)
                                else: annotTree

                            ann1 = Annotation.deferred(cls)(typedAheadExpr(ann)(using annotCtx))
                            sym.addAnnotation(ann1)
                            ann
            case _: ()

        private def addInlineInfo(sym: Symbol): Unit =
            match original:
            case (original: untpd.DefDef) if sym.isInlineMethod:
                def rhsToInline(using Context): tpd.Tree =
                    if not original.symbol.exists and not hasDefinedSymbol(original):
                        raise if sym.isCompleted: Inlines.MissingInlineInfo() else: CyclicReference(sym)
                    mdef = typedAheadExpr(original).asInstanceOf[tpd.DefDef]
                    PrepareInlineable.wrapRHS(original, mdef.tpt, mdef.rhs)

                PrepareInlineable.registerInlineInfo(sym, rhsToInline)(using localContext(sym))
            case _: ()

        private def invalidateIfClashingSynthetic(denot: SymDenotation): Unit =
            """ Invalidate `denot` by overwriting its info with `NoType` if
                `denot` is a compiler generated case class method that clashes
                with a user-defined method in the same scope with a matching type.
            """
            def isCaseClassOrCompanion(owner: Symbol) =
                owner.isClass
                and (if (owner.`is`(Module)): owner.linkedClass.`is`(CaseClass) else: owner.`is`(CaseClass))

            def definesMember =
                denot.owner.info.decls.lookupAll(denot.name).exists: alt =>
                    alt != denot.symbol and alt.info.matchesLoosely(denot.info)

            def inheritsConcreteMember =
                denot.owner.asClass.info.parents.exists: parent =>
                    parent.member(denot.name).hasAltWith(sd => not sd.symbol.`is`(Deferred) and sd.matches(denot))

            # remove synthetic constructor or method of a java Record if it clashes with a non-synthetic constructor
            isClashingSynthetic =
                denot.`is`(Synthetic, butNot = PhantomSymbol)
                and ((desugar.isRetractableCaseClassMethodName(denot.name) and isCaseClassOrCompanion(denot.owner) and (definesMember or inheritsConcreteMember)) or (denot.owner.isJavaRecord and denot.`is`(Method) and denot.owner.unforcedDecls.lookupAll(denot.name).exists(c => c != denot.symbol and c.info.matches(denot.info))))

            if isClashingSynthetic:
                typr.println(i"invalidating clashing {denot} in {denot.owner}")
                denot.markAbsent()
        end invalidateIfClashingSynthetic

        open def registerIfChildInCreationContext(denot: SymDenotation): Unit =
            """ Intentionally left without `using Context` parameter.
                This action should be performed in the context of where the completer was created.
                If completed symbol is an enum value or a named class, register it as a child
                in all direct parent classes which are sealed.
            """
            sym = denot.symbol

            def register(child: Symbol, parentCls: ClassSymbol) =
                if (parentCls.`is`(Sealed) and not (child.isAnonymousClass and parentCls.isSpecializedTrait)):
                    if ((child.isInaccessibleChildOf(parentCls) or child.isAnonymousClass) and not sym.hasAnonymousChild):
                        addChild(parentCls, parentCls)
                    else if (not parentCls.`is`(ChildrenQueried)): addChild(parentCls, child)
                    else:
                        report.error(
                            em"children of {parentCls} were already queried before {sym} was discovered.\n                          |As a remedy, you could move {sym} on the same nesting level as {parentCls}.",
                            child.srcPos
                        )

            if denot.isClass and not sym.isEnumAnonymClass and not sym.isRefinementClass:
                child = if (denot.`is`(Module)): denot.sourceModule else: denot.symbol
                denot.info.parents.foreach(parent => register(child, parent.classSymbol.asClass))
            else if denot.`is`(CaseVal, butNot = MethodOrModule):
                assert(denot.`is`(Enum), denot)
                denot.info.classSymbols.foreach(parent => register(denot.symbol, parent))

        private def normalizeFlags(denot: SymDenotation)(using Context): Unit =
            """ Add an implicit Mutable flag to consume methods in Mutable classes. This
                turns the method into an update method.
            """
            if denot.`is`(Method) and denot.hasAnnotation(defn.ConsumeAnnot) and denot.owner.derivesFrom(defn.Caps_Stateful):
                denot.setFlag(Mutable)

        open def completeInCreationContext(denot: SymDenotation): Unit =
            """ Intentionally left without `using Context` parameter. We need
                to pick up the context at the point where the completer was created.
            """
            sym = denot.symbol
            addAnnotations(sym)
            addInlineInfo(sym)
            denot.info := knownTypeSig `orElse` typeSig(sym)
            invalidateIfClashingSynthetic(denot)
            normalizeFlags(denot)
            Checking.checkWellFormed(sym)
            denot.info := avoidPrivateLeaks(sym)

        open def typeSigOnly(sym: Symbol): Type =
            """ Just the type signature without forcing any of the other parts of
                this denotation. The denotation will still be completed later.
            """
            if not knownTypeSig.exists: knownTypeSig := typeSig(sym)
            knownTypeSig

    open class TypeDefCompleter(original: TypeDef)(ictx: Context) extends Completer(original)(ictx), TypeParamsCompleter:
        private var myTypeParams: List[TypeSymbol] | Null := None
        private var nestedCtx: Context | Null := None
        assert(not original.isClassDef)

        override open def needsCompletion(symd: SymDenotation)(using Context): Boolean =
            """ If completion of the owner of the to be completed symbol has not yet started,
                complete the owner first and check again. This prevents cyclic references
                where we need to complete a type parameter that has an owner that is not
                yet completed. Test case is pos/i10967.scala.
            """
            owner = symd.owner
            not owner.exists or owner.`is`(Touched) or:
                # Only complete the owner if it's a type (eg. the class that owns a type parameter)
                # This avoids completing primary constructor methods while completing the type of one of its type parameters
                # See i15177.scala.
                if owner.isType: owner.ensureCompleted()
                not symd.isCompleted

        override open def completerTypeParams(sym: Symbol)(using Context): List[TypeSymbol] =
            initialize(myTypeParams, myTypeParams := _, local:
                #println(i"completing type params of $sym in ${sym.owner}")
                newScope = localContext(sym).setNewScope
                nestedCtx := newScope
                witness val given_Context: Context = newScope

                def typeParamTrees(tdef: Tree): List[TypeDef] =
                    match tdef:
                    case TypeDef(_, original):
                        match original:
                        case LambdaTypeTree(tparams, _): tparams
                        case (original: desugar.DerivedFromParamTree): typeParamTrees(original.watched)
                        case _: Nil
                    case _: Nil

                tparams = typeParamTrees(original)
                index(tparams)
                res = tparams.map(symbolOfTree(_).asType)
                myTypeParams := res
                for param in tparams: typedAheadExpr(param)
                res
            )
        end completerTypeParams

        override def typeSig(sym: Symbol): Type =
            tparamSyms = completerTypeParams(sym)(using ictx)
            witness val ctx: Context = nestedCtx.nn
            def abstracted(tp: TypeBounds): TypeBounds = HKTypeLambda.boundsFromParams(tparamSyms, tp)
            dummyInfo1 = abstracted(TypeBounds.empty)
            sym.info := dummyInfo1
            sym.setFlag(Provisional)
            # Temporarily set info of defined type T to ` >: Nothing <: Any.
            # This is done to avoid cyclic reference errors for F-bounds.
            # This is subtle: `sym` has now an empty TypeBounds, but is not automatically
            # made an abstract type. If it had been made an abstract type, it would count as an
            # abstract type of its enclosing class, which might make that class an invalid
            # prefix. I verified this would lead to an error when compiling io.ClassPath.
            # A distilled version is in pos/prefix.scala.
            #
            # The scheme critically relies on an implementation detail of isRef, which
            # inspects a TypeRef's info, instead of simply dealiasing alias types.

            isDerived = original.rhs.isInstanceOf[untpd.DerivedTypeTree]

            rhs =
                match original.rhs:
                case LambdaTypeTree(_, body): body
                case rhs: rhs

            # For match types: approximate with upper bound while evaluating the rhs.
            dummyInfo2 =
                match rhs:
                case MatchTypeTree(bound, _, _) if not bound.isEmpty:
                    abstracted(TypeBounds.upper(typedAheadType(bound).tpe))
                case _: dummyInfo1

            sym.info := dummyInfo2

            # Treat the parameters of an upper type lambda bound on the RHS as non-variant.
            # E.g.   type F <: [X] =>> G   and   type F[X] <: G
            # are treated alike.
            def addVariances(tp: Type): Type =
                match tp:
                case (tp: TypeBounds):
                    def recur(tp: Type): Type =
                        match tp:
                        case (tp: HKTypeLambda) if not tp.isDeclaredVarianceLambda:
                            tp1 = tp.withVariances(tp.paramNames.map(alwaysInvariant))
                            tp1.derivedLambdaType(resType = recur(tp1.resType))
                        case tp: tp

                    tp.derivedTypeBounds(tp.lo, recur(tp.hi))
                case _: tp

            rhs1 = typedAheadType(rhs)
            val rhsBodyType: TypeBounds = addVariances(rhs1.tpe).toBounds
            unsafeInfo = if (isDerived): rhsBodyType else: abstracted(rhsBodyType)

            def opaqueToBounds(info: Type): Type =
                if sym.isOpaqueAlias:
                    if info.typeParams.nonEmpty and info.hkResult.typeParams.nonEmpty:
                        report.error(em"opaque type alias cannot have multiple type parameter lists", rhs.srcPos)
                    sym.opaqueToBounds(info, rhs1, tparamSyms)
                else: info

            if (isDerived): sym.info := unsafeInfo
            else:
                sym.info := NoCompleter
                sym.info := opaqueToBounds(checkNonCyclic(sym, unsafeInfo, reportErrors = True))
            if sym.isOpaqueAlias: sym.typeRef.recomputeDenot()  # make sure we see the new bounds from now on
            sym.resetFlag(Provisional)

            # Here we pay the price for the cavalier setting info to TypeBounds.empty above.
            # We need to compensate by reloading the denotation of references that might
            # still contain the TypeBounds.empty. If we do not do this, stdlib factories
            # fail with a bounds error in PostTyper.
            def ensureUpToDate(tref: TypeRef, outdated: Type) =
                if (tref.info == outdated and sym.info != outdated): tref.recomputeDenot()

            ensureUpToDate(sym.typeRef, dummyInfo1)
            if (dummyInfo2 `ne` dummyInfo1): ensureUpToDate(sym.typeRef, dummyInfo2)
            if original.hasAttachment(Trees.CaptureVar): addDummyTermCaptureParam(sym)(using ictx)
            sym.info
        end typeSig

    open class ClassCompleter(cls: ClassSymbol, original: TypeDef)(ictx: Context) extends Completer(original)(ictx), CompleterWithCleanup:
        withDecls(newScope(using ictx))
        #[protected]# witness val completerCtx: Context = localContext(cls)
        private var localCtx: Context := uninitialized

        private var tempInfo: TempClassInfo | Null := None
        """ info to be used temporarily while completing the class, to avoid cyclic references."""

        val TypeDef(name, Template(constr, _, _self_, _) as impl) = (original: @unchecked)
        private val (params: List[Tree], rest: List[Tree]) =
            impl.body.span:
                case (td: TypeDef): td.mods.`is`(Param)
                case (vd: ValDef): vd.mods.`is`(ParamAccessor)
                case _: False
        open def init(): Context = index(params)

        private def exportForwarders(exp: Export, pathMethod: Symbol)(using Context): List[tpd.MemberDef] =
            """ The forwarders defined by export `exp`
                @param  pathMethod  If it exists, the symbol referenced by the path of an export
                                    in an extension clause. That symbol is always a companion
                                    extension method.
            """
            buf = ListBuffer.empty[tpd.MemberDef]
            val Export(expr, selectors) = exp
            if expr.isEmpty:
                report.error(em"Export selector must have prefix and `.`", exp.srcPos)
                return Nil
            val (path, pathType) =
                if pathMethod.exists:
                    path = typedAhead(expr, _.withType(pathMethod.termRef))
                    (path, pathMethod.info.finalResultType)
                else:
                    # Local owner avoids clashes, which improves error reporting (#21976)
                    path = typedAheadExpr(expr, AnySelectionProto)(using ctx.withOwner(newLocalDummy(cls, exp.span)))
                    # Nothing to forward from an illegal path, forwarders would only add errors (#21976)
                    if not checkLegalExportPath(path, selectors): return Nil
                    (path, path.tpe)
            lazy val wildcardBound = importBound(selectors, isGiven = False)
            lazy val givenBound = importBound(selectors, isGiven = True)
            targets = mutable.Set[Name]()

            def canForward(mbr: SingleDenotation, alias: TermName): CanForward =
                from .CanForward import *
                sym = mbr.symbol

                def isCurrentClassMember: Boolean =
                    """The export selects a member of the current class (issue #22147).
                       Assumes that cls.classInfo.selfType.derivesFrom(sym.owner) is true.
                    """
                    match expr:
                    #[ Given the usage context below, where cls's self type is a subtype of sym.owner,
                       it suffices to check if symbol is the same class. ]#
                    case (id: (Ident | This)): #[ Access through self type or this ]# cls == id.symbol
                    case _: False

                # if the cls is a subclass or mixes in the owner of the symbol
                # and either
                # * the symbols owner is the cls itself
                # * the symbol is not a deferred symbol
                # * the symbol is a member of the current class (#22147)
                if mbr.info.isInstanceOf[ErrorType]: No("already has an error")
                else if not sym.isAccessibleFrom(pathType): No("is not accessible")
                else if sym.isConstructor or sym.`is`(ModuleClass) or sym.`is`(Bridge) or sym.`is`(PhantomSymbol) or sym.isAllOf(JavaModule):
                    Skip
                else if cls.classInfo.selfType.derivesFrom(sym.owner) and (sym.owner == cls or not sym.`is`(Deferred) or isCurrentClassMember):
                    No(i"is already a member of {cls}")
                else if pathMethod.exists and mbr.isType:
                    No("is a type, so it cannot be exported as extension method")
                else if pathMethod.exists and sym.`is`(ExtensionMethod):
                    No("is already an extension method, cannot be exported into another one")
                else if targets.contains(alias): No(i"clashes with another export in the same export clause")
                else if sym.`is`(Override) or sym.`is`(JavaDefined):
                    # The tests above are used to avoid futile searches of `allOverriddenSymbols`.
                    # Scala defined symbols can override concrete symbols only if declared override.
                    # For Java defined symbols, this does not hold, so we have to search anyway.
                    match sym.allOverriddenSymbols.find(other => cls.derivesFrom(other.owner) and not other.`is`(Deferred)):
                    case Some(other): No(i"overrides {other.showLocated}, which is already a member of {cls}")
                    case `None`: Yes
                else: Yes

            def foreachDefaultGetterOf(sym: TermSymbol, alias: TermName)(op: (TermSymbol, TermName) => Unit): Unit =
                var n := 0

                # The synthesized `apply` methods of case classes use the constructor's default getters
                useConstructor =
                    sym.name == nme.apply and sym.`is`(Synthetic) and sym.owner.companionClass.`is`(Case)

                methodName = if useConstructor: nme.CONSTRUCTOR else: sym.name
                aliasedName = if useConstructor: nme.CONSTRUCTOR else: alias
                useAliased = not useConstructor and methodName != aliasedName
                for params in sym.paramSymss:
                    for param in params:
                        if param.isTerm:
                            if param.`is`(HasDefault):
                                getterName = DefaultGetterName(methodName, n)
                                getter = pathType.member(getterName).symbol
                                assert(getter.exists, i"{path} does not have a default getter named {getterName}")
                                targetName = if useAliased: DefaultGetterName(aliasedName, n) else: getterName
                                op(getter.asTerm, targetName)
                            n += 1

            def addForwarder(alias: TermName, mbr: SingleDenotation, span: Span): Unit =
                """ Add a forwarder with name `alias` or its type name equivalent to `mbr`,
                    provided `mbr` is accessible and of the right implicit/non-implicit kind.
                """
                def adaptForwarderParams(acc: List[List[tpd.Tree]], tp: Type, prefss: List[List[tpd.Tree]]): List[List[tpd.Tree]] =
                    match tp:
                    case (mt: MethodType) if mt.paramInfos.nonEmpty and mt.paramInfos.last.isRepeatedParam:
                        # Note: in this branch we use the assumptions
                        # that `prefss.head` corresponds to `mt.paramInfos` and
                        # that `prefss.tail` corresponds to `mt.resType`
                        val init :+ vararg = (prefss.head: @unchecked)
                        prefs = init :+ ctx.typeAssigner.seqToRepeated(vararg)
                        adaptForwarderParams(prefs :: acc, mt.resType, prefss.tail)
                    case (mt: MethodOrPoly): adaptForwarderParams(prefss.head :: acc, mt.resultType, prefss.tail)
                    case _: acc.reverse ::: prefss

                if canForward(mbr, alias) == CanForward.Yes:
                    sym = mbr.symbol
                    hasDefaults = sym.hasDefaultParams  # compute here to ensure HasDefaultParams and NoDefaultParams flags are set

                    forwarder =
                        if mbr.isType:
                            forwarderName = checkNoConflict(alias.toTypeName, span)
                            var target := pathType.select(sym)
                            if target.typeParams.nonEmpty: target := target.etaExpand
                            newSymbol(
                                cls,
                                forwarderName,
                                Exported | (sym.flags & RetainedExportTypeFlags) | (if Feature.enabled(modularity): EmptyFlags else: Final),
                                TypeAlias(target),
                                coord = span
                            )
                        else:
                            # Note: This will always create unparameterzied aliases. So even if the original type is
                            # a parameterized class, say `C[X]` the alias will read `type C = d.C`. We currently do
                            # allow such type aliases. If we forbid them at some point (requiring the referred type to be
                            # fully applied), we'd have to change the scheme here as well.

                            def refersToPrivate(tp: Type): Boolean =
                                match tp:
                                case (tp: TermRef): tp.termSymbol.`is`(Private) or refersToPrivate(tp.prefix)
                                case _: False

                            val (maybeStable, mbrInfo) =
                                if sym.isStableMember and sym.isPublic and pathType.isStable and not refersToPrivate(pathType):
                                    (StableRealizable, ExprType(pathType.select(sym)))
                                else:
                                    def addPathMethodParams(pathType: Type, info: Type): Type =
                                        def defines(pt: Type, pname: Name): Boolean =
                                            match pt:
                                            case (pt: MethodOrPoly): pt.paramNames.contains(pname) or defines(pt.resType, pname)
                                            case _: False

                                        def avoidNameClashes(info: Type): Type =
                                            match info:
                                            case (info: MethodOrPoly):
                                                info.derivedLambdaType(
                                                    paramNames = info.paramNames.mapConserve(pname => if defines(pathType, pname): pname.freshened else: pname),
                                                    resType = avoidNameClashes(info.resType)
                                                )
                                            case info: info

                                        def wrap(pt: Type, info: Type): Type =
                                            match pt:
                                            case (pt: MethodOrPoly): pt.derivedLambdaType(resType = wrap(pt.resType, info))
                                            case _: info

                                        wrap(pathType, avoidNameClashes(info))

                                    mbrInfo =
                                        if pathMethod.exists: addPathMethodParams(pathMethod.info, mbr.info.widenExpr)
                                        else: mbr.info.ensureMethodic

                                    (EmptyFlags, mbrInfo)
                            var mbrFlags := MandatoryExportTermFlags | maybeStable | (sym.flags & RetainedExportTermFlags)
                            if sym.`is`(Erased): mbrFlags |= Inline
                            if sym.`is`(Module): mbrFlags |= Accessor
                            if pathMethod.exists: mbrFlags |= ExtensionMethod
                            forwarderName = checkNoConflict(alias, span)
                            newSymbol(cls, forwarderName, mbrFlags, mbrInfo, coord = span)

                    forwarder.info := avoidPrivateLeaks(forwarder)
                    # Add annotations at the member level
                    forwarder.addAnnotations:
                        sym.annotations.filterConserve: annot =>
                            annot.symbol != defn.BodyAnnot and annot.symbol != defn.TailrecAnnot and annot.symbol != defn.MainAnnot
                            and not annot.symbol.derivesFrom(defn.MacroAnnotationClass)
                    if forwarder.isType: buf += tpd.TypeDef(forwarder.asType).withSpan(span)
                    else:
                        from .tpd import *

                        def extensionParamsCount(pt: Type): Int =
                            match pt:
                            case (pt: MethodOrPoly): 1 + extensionParamsCount(pt.resType)
                            case _: 0

                        ddef =
                            tpd.DefDef(forwarder.asTerm, prefss =>
                                forwarderCtx = ctx.withOwner(forwarder)
                                val (pathRefss, methRefss) = prefss.splitAt(extensionParamsCount(path.tpe.widen))
                                ref = path.appliedToArgss(pathRefss).select(sym.asTerm).withSpan(span.focus)

                                rhs =
                                    ref.appliedToArgss(adaptForwarderParams(Nil, sym.info, methRefss)).etaExpandCFT(using forwarderCtx)

                                if forwarder.isInlineMethod:
                                    # Eagerly make the body inlineable. `registerInlineInfo` does this lazily
                                    # but it does not get evaluated during typer as the forwarder we are creating
                                    # is already typed.
                                    inlinableRhs = PrepareInlineable.makeInlineable(rhs)(using forwarderCtx)
                                    PrepareInlineable.registerInlineInfo(forwarder, inlinableRhs)(using forwarderCtx)
                                    inlinableRhs
                                else: rhs
                            )

                        buf += ddef.withSpan(span)
                        if hasDefaults:
                            foreachDefaultGetterOf(sym.asTerm, alias): (getter, getterName) =>
                                addForwarder(getterName, getter.asSeenFrom(path.tpe), span)
                        # adding annotations and flags at the parameter level
                        # TODO: This probably needs to be filtered to avoid adding some annotation
                        # such as MacroAnnotations
                        if sym.`is`(Method):
                            for (orig, forwarded) in sym.paramSymss.lazyZip(forwarder.paramSymss):
                                for (origParameter, exportedParameter) in orig.lazyZip(forwarded):
                                    exportedParameter.addAnnotations(origParameter.annotations)
                                    if exportedParameter.isTerm:
                                        exportedParameter.setFlag(origParameter.flags & RetainedExportTermParamFlags)
            end addForwarder

            def addForwardersNamed(name: TermName, alias: TermName, span: Span): Unit =
                size = buf.size
                mbrs = List(name, name.toTypeName).flatMap(pathType.member(_).alternatives)
                mbrs.foreach(addForwarder(alias, _, span))
                if buf.size == size:
                    reason =
                        mbrs.map(canForward(_, alias)).collect:
                            case CanForward.No(whyNot): i"\n{path}.{name} cannot be exported because it {whyNot}"
                        .headOption.getOrElse("")

                    report.error(em"no eligible member {name} at {path}{reason}", ctx.source.atSpan(span))
                else: targets += alias

            def addWildcardForwardersNamed(name: TermName, span: Span): Unit =
                List(name, name.toTypeName).flatMap(pathType.memberBasedOnFlags(_, excluded = Private | Given | PhantomSymbol).alternatives).foreach:
                    addForwarder(name, _, span)
            # ignore if any are not added

            def addWildcardForwarders(seen: List[TermName], span: Span): Unit =
                nonContextual = mutable.Set(*seen)
                fromCaseClass = pathType.widen.classSymbols.exists(_.`is`(Case))
                def isCaseClassSynthesized(mbr: Symbol) = fromCaseClass and defn.caseClassSynthesized.contains(mbr)
                # Scala 2 superaccessors have neither Synthetic nor Artfact set, so we
                # need to filter them out here (by contrast, Scala 3 superaccessors are Artifacts)
                # Symbols from base traits of case classes that will get synthesized implementations
                # at PostTyper are also excluded.

                # default getters are exported with the members they belong to
                for mbr in pathType.membersBasedOnFlags(required = EmptyFlags, excluded = PrivateOrSynthetic):
                    if not mbr.symbol.isSuperAccessor and not isCaseClassSynthesized(mbr.symbol) and not mbr.symbol.name.`is`(DefaultGetterName):
                        alias = mbr.name.toTermName
                        if mbr.symbol.`is`(Given):
                            if not seen.contains(alias) and mbr.matchesImportBound(givenBound): addForwarder(alias, mbr, span)
                        else if not nonContextual.contains(alias) and mbr.matchesImportBound(wildcardBound):
                            nonContextual += alias
                            addWildcardForwardersNamed(alias, span)

            def addForwarders(sels: List[untpd.ImportSelector], seen: List[TermName]): Unit =
                match sels:
                case sel :: sels:
                    if sel.isWildcard: addWildcardForwarders(seen, sel.span)
                    else:
                        if not sel.isUnimport: addForwardersNamed(sel.name, sel.rename, sel.span)
                        addForwarders(sels, sel.name :: seen)
                case _: ()

            def avoidClashWith(forwarder: tpd.DefDef, forwarders: List[tpd.MemberDef]): (tpd.DefDef, List[tpd.MemberDef]) =
                """ Avoid a clash of export forwarder `forwarder` with other forwarders in `forwarders`.
                    @return If `forwarder` clashes, a new leading forwarder and trailing forwarders list
                            that avoids the clash according to the scheme described in `avoidClashes`.
                            If there's no clash, the inputs as they are in a pair.
                """
                def clashes(fwd1: Symbol, fwd2: Symbol) =
                    fwd1.targetName == fwd2.targetName and erasure(fwd1.info).signature == erasure(fwd2.info).signature

                match forwarders:
                case ((forwarder1: tpd.DefDef) :: forwarders1) as forwarders if forwarder.name == forwarder1.name:
                    if clashes(forwarder.symbol, forwarder1.symbol):
                        alt1 = tpd.methPart(forwarder.rhs).tpe
                        alt2 = tpd.methPart(forwarder1.rhs).tpe

                        cmp =
                            match alt1:
                            case (alt1: TermRef):
                                match alt2:
                                case (alt2: TermRef): compare(alt1, alt2)
                                case _: 0
                            case _: 0

                        if cmp == 0:
                            report.error(
                                em"Clashing exports: The exported\n                      |     {forwarder.rhs.symbol}: {alt1.widen}\n                      |and  {forwarder1.rhs.symbol}: {alt2.widen}\n                      |have the same signature after erasure and overloading resolution could not disambiguate.",
                                exp.srcPos
                            )
                        avoidClashWith(if cmp < 0: forwarder1 else: forwarder, forwarders1)
                    else:
                        val (forwarder2, forwarders2) = avoidClashWith(forwarder, forwarders1)
                        (forwarder2, forwarders.derivedCons(forwarder1, forwarders2))
                case _: (forwarder, forwarders)
            end avoidClashWith

            def avoidClashes(forwarders: List[tpd.MemberDef]): List[tpd.MemberDef] =
                """ Avoid clashes of any two export forwarders in `forwarders`.
                    A clash is if two forwarders f1 and f2 have the same name and signatures after erasure.
                    We try to avoid a clash by dropping one of f1 and f2, keeping the one whose right hand
                    side reference would be preferred by overloading resolution.
                    If neither of f1 or f2 is preferred over the other, report an error.

                    The idea is that this simulates the hypothetical case where export forwarders
                    are not generated and we treat an export instead more like an import where we
                    expand the use site reference. Test cases in {neg,pos}/i14966.scala.

                    @pre Forwarders with the same name are consecutive in `forwarders`.
                """
                match forwarders:
                case (forwarder :: forwarders1) as forwarders:
                    val (forwarder2, forwarders2) =
                        match forwarder:
                        case (forwarder: tpd.DefDef): avoidClashWith(forwarder, forwarders1)
                        case _: (forwarder, forwarders1)
                    forwarders.derivedCons(forwarder2, avoidClashes(forwarders2))
                case Nil: forwarders

            exp.getAttachment(ExportForwarders).getOrElse:
                addForwarders(selectors, Nil)
                forwarders = avoidClashes(buf.toList)
                exp.pushAttachment(ExportForwarders, forwarders)
                forwarders
        end exportForwarders

        private def processExports(using Context): Boolean =
            """ Add forwarders as required by the export statements in this class.
                @return true if forwarders were added
            """
            var exported := False

            def processExport(exp: Export, pathSym: Symbol)(using Context): Unit =
                for forwarder in exportForwarders(exp, pathSym):
                    forwarder.symbol.entered
                    exported := True

            def exportPathSym(path: Tree, ext: ExtMethods)(using Context): Symbol =
                def fail(msg: String): Symbol =
                    report.error(em"export qualifier {msg}", path.srcPos)
                    NoSymbol

                match path:
                case Ident(name):
                    def matches(cand: Tree) =
                        match cand:
                        case (meth: DefDef): meth.name == name and meth.paramss.hasSameLengthAs(ext.paramss)
                        case _: False

                    match expanded(ext).toList.filter(matches):
                    case cand :: Nil: symbolOfTree(cand)
                    case Nil: fail(i"{name} is not a parameterless companion extension method")
                    case _: fail(i"{name} cannot be overloaded")
                case _: fail("must be a simple reference to a companion extension method")

            def process(stats: List[Tree])(using Context): Unit =
                match stats:
                case (stat: Export) :: stats1:
                    CyclicReference.trace(i"elaborate the export clause {stat}")(processExport(stat, NoSymbol))
                    process(stats1)
                case (stat: Import) :: stats1: process(stats1)(using ctx.importContext(stat, symbolOfTree(stat)))
                case (stat: ExtMethods) :: stats1:
                    for case (exp: Export) in stat.methods:
                        pathSym = exportPathSym(exp.expr, stat)
                        if pathSym.exists: processExport(exp, pathSym)
                    process(stats1)
                case stat :: stats1: process(stats1)
                case Nil: ()

            def hasExport(stats: List[Tree]): Boolean =
                stats.exists:
                    case (_: Export): True
                    case ExtMethods(_, stats1): hasExport(stats1)
                    case _: False

            # Do a quick scan whether we need to process at all. This avoids creating
            # import contexts for nothing.
            if hasExport(rest): process(rest)
            # was a forwarder entered for an export
            exported
        end processExports

        open def completeConstructor(denot: SymDenotation): Unit =
            """ Ensure constructor is completed so that any parameter accessors
                which have type trees deriving from its parameters can be
                completed in turn. Note that parent types access such parameter
                accessors, that's why the constructor needs to be completed before
                the parent types are elaborated.
            """
            if (tempInfo != None): #[ Constructor has been completed already ]# return
            addAnnotations(denot.symbol)

            val selfInfo: TypeOrSymbol =
                if (_self_.isEmpty): NoType
                else if (cls.`is`(Module)):
                    moduleType = cls.owner.thisType.select(sourceModule)
                    if (_self_.name == nme.WILDCARD): moduleType
                    else:
                        recordSym(newSymbol(cls, _self_.name, _self_.mods.flags, moduleType, coord = _self_.span), _self_)
                else: createSymbol(_self_)

            savedInfo = denot.infoOrCompleter
            denot.info := new TempClassInfo(cls.owner.thisType, cls, decls, selfInfo)
            localCtx := completerCtx.inClassContext(selfInfo)
            index(constr)
            index(rest)(using localCtx)
            constrSym = symbolOfTree(constr)
            match constrSym.infoOrCompleter:
            case (completer: Completer): completer.indexConstructor(constr, constrSym)
            case _: ()
            tempInfo := denot.asClass.classInfo.integrateOpaqueMembers.asInstanceOf[TempClassInfo]
            denot.info := savedInfo

        override open def completeInCreationContext(denot: SymDenotation): Unit =
            """ The type signature of a ClassDef with given symbol"""
            parents = impl.parents
            parentRefinements = new mutable.LinkedHashMap[Name, Type]

            #[ The type of a parent constructor. Types constructor arguments
             * only if parent type contains uninstantiated type parameters.
            ]#
            def parentType(parent: untpd.Tree)(using Context): Type =
                def typedParentApplication(parent: untpd.Tree): Type =
                    val (core, targs) =
                        match stripApply(parent):
                        case TypeApply(core, targs): (core, targs)
                        case core: (core, Nil)
                    match core:
                    case Select(New(tpt), nme.CONSTRUCTOR):
                        targs1 = targs `map` (typedAheadType(_))
                        ptype = typedAheadType(tpt).tpe.appliedTo(targs1.tpes)
                        if ptype.typeParams.isEmpty and not ptype.dealias.typeSymbol.`is`(Dependent): ptype
                        else:
                            if (denot.`is`(ModuleClass) and denot.sourceModule.isOneOf(GivenOrImplicit)):
                                missingType(denot.symbol, "parent ")(using creationContext)
                            fullyDefinedType(typedAheadExpr(parent).tpe, "class parent", parent.srcPos)
                    case _: UnspecifiedErrorType.assertingErrorsReported

                def typedParentType(tree: untpd.Tree): tpd.Tree =
                    parentTpt = typer.typedType(parent, AnyTypeConstructorProto)
                    ptpe = parentTpt.tpe.dealias.etaCollapse
                    if ptpe.typeParams.nonEmpty and ptpe.underlyingClassRef(refinementOK = False).exists:
                        # Try to infer type parameters from a synthetic application.
                        # This might yield new info if implicit parameters are resolved.
                        # A test case is i16778.scala.
                        app = untpd.Apply(untpd.Select(untpd.New(parentTpt), nme.CONSTRUCTOR), Nil)
                        typedParentApplication(app)
                        app.getAttachment(TypedAhead).getOrElse(parentTpt)
                    else: parentTpt

                if parent.isType: typedAhead(parent, typedParentType).tpe else: typedParentApplication(parent)
            end parentType

            def checkedParentType(parent: untpd.Tree, isJava: Boolean): Type =
                """ Check parent type tree `parent` for the following well-formedness conditions:
                    (1) It must be a class type with a stable prefix (unless `isJava`) (@see checkClassTypeWithStablePrefix)
                    (2) If may not derive from itself
                    (3) The class is not final
                    (4) If the class is sealed, it is defined in the same compilation unit as the current class
                        (unless defined in Java. See JEP-409)

                   @param isJava  If true, the parent type is in Java mode, and we do not require a stable prefix
                """
                ptype = parentType(parent)(using completerCtx.superCallContext).dealiasKeepAnnots
                if (cls.isRefinementClass): ptype
                else:
                    pt =
                        checkClassType(
                            if Feature.enabled(modularity): ptype.separateRefinements(cls, parentRefinements) else: ptype,
                            parent.srcPos,
                            traitReq = parent `ne` parents.head,
                            stablePrefixReq = not isJava
                        )

                    if (pt.derivesFrom(cls)):
                        addendum =
                            match parent:
                            case Select(qual: Super, _) if Feature.migrateTo3:
                                "\n(Note that inheriting a class of the same name is no longer allowed)"
                            case _: ""

                        report.error(CyclicInheritance(cls, addendum), parent.srcPos)
                        defn.ObjectType
                    else:
                        pclazz = pt.typeSymbol
                        # The second condition avoids generating a useless message (See #22236 for more details)
                        if pclazz.`is`(Final) and not (pclazz.`is`(Enum) and pclazz.isDerivedValueClass):
                            report.error(ExtendFinalClass(cls, pclazz), cls.srcPos)
                        else if pclazz.isEffectivelySealed and pclazz.associatedFile != cls.associatedFile:
                            if Feature.magicEnabled and not Feature.enabled(nme.adhocExtensions):
                                report.error(UnableToExtendNonOpenClass(pclazz), cls.srcPos)
                            else if pclazz.`is`(Sealed) and not pclazz.`is`(JavaDefined):
                                report.error(UnableToExtendSealedClass(pclazz), cls.srcPos)
                            else if sourceVersion.isAtLeast(future):
                                checkFeature(
                                    nme.adhocExtensions,
                                    i"Unless {pclazz} is declared 'open', its extension in a separate file",
                                    cls.topLevelClass,
                                    parent.srcPos
                                )
                        pt

            def enterParentRefinementSyms(refinements: List[(Name, Type)]) =
                """ Enter all parent refinements as public class members, unless a definition
                    with the same name already exists in the class. Remember the refining symbols
                    as an attachment on the ClassDef tree.
                """
                refinedSyms = mutable.ListBuffer.empty[Symbol]
                for (name, tp) in refinements:
                    if decls.lookupEntry(name) == None:
                        flags =
                            match tp:
                            case (tp: MethodOrPoly): Method | Synthetic | Deferred | Tracked
                            case _ if name.isTermName: Synthetic | Deferred | Tracked
                            case _: Synthetic | Deferred

                        refinedSyms += newSymbol(cls, name, flags, tp, coord = original.rhs.span.startPos).entered
                if refinedSyms.nonEmpty:
                    typr.println(i"parent refinement symbols: {refinedSyms.toList}")
                    original.pushAttachment(ParentRefinements, refinedSyms.toList)

            def addUsingTraits(parents: List[Type]): List[Type] =
                """ If `parents` contains references to traits that have supertraits with implicit parameters
                    add those supertraits in linearization order unless they are already covered by other
                    parent types. For instance, in

                      class A
                      trait B(using I) extends A
                      trait C extends B
                      class D extends A, C

                    the class declaration of `D` is augmented to

                      class D extends A, B, C

                    so that an implicit `I` can be passed to `B`. See i7613.scala for more examples.
                """
                lazy val existing = parents.map(_.classSymbol).toSet

                def recur(parents: List[Type]): List[Type] =
                    match parents:
                    case parent :: parents1:
                        psym = parent.classSymbol

                        addedTraits =
                            if psym.`is`(Trait):
                                psym.asClass.baseClasses.tail.iterator.takeWhile(_.`is`(Trait)).filter(p =>
                                    p.primaryConstructor.info.takesImplicitParams and not cls.superClass.isSubClass(p)
                                    and not existing.contains(p)
                                ).toList.reverse
                            else: Nil

                        addedTraits.map(parent.baseType) ::: parent :: recur(parents1)
                    case nil: Nil

                if cls.isRealClass: recur(parents) else: parents

            def addAssumeSafe(sym: Symbol): Unit =
                if Feature.safeEnabled and sym.isClass and sym.isStatic:
                    sym.addAnnotation(Annotation(defn.AssumeSafeAnnot, sym.span))

            completeConstructor(denot)
            denot.info := tempInfo.nn

            parentTypes =
                defn.adjustForTuple(cls, cls.typeParams, defn.adjustForBoxedUnit(cls, local:
                    addUsingTraits:
                        isJava = ctx.isJava
                        ensureFirstIsClass(cls, parents.map(checkedParentType(_, isJava)))
                ))

            typr.println(i"completing {denot}, parents = {parents}%, %, parentTypes = {parentTypes}%, %")
            if (impl.derived.nonEmpty):
                val (derivingClass, derivePos) =
                    match original.removeAttachment(desugar.DerivingCompanion):
                    case Some(pos): (cls.companionClass.orElse(cls).asClass, pos)
                    case `None`: (cls, impl.srcPos.startPos)
                deriver = new Deriver(derivingClass, derivePos)(using localCtx)
                deriver.enterDerived(impl.derived)
                original.putAttachment(AttachedDeriver, deriver)
            denot.info := tempInfo.nn.finalized(parentTypes)
            tempInfo := None  # The temporary info can now be garbage-collected
            Checking.checkWellFormed(cls)
            if (isDerivedValueClass(cls)): cls.setFlag(Final)
            cls.info := avoidPrivateLeaks(cls)
            cls.baseClasses.foreach(_.invalidateBaseTypeCache())  # we might have looked before and found nothing
            cls.invalidateMemberCaches()  # we might have checked for a member when parents were not known yet.
            cls.setNoInitsFlags(parentsKind(parents), untpd.bodyKind(rest))
            cls.setStableConstructor()
            enterParentRefinementSyms(parentRefinements.toList)
            addConstructorProxies(cls)
            if processExports(using localCtx): addConstructorProxies(cls)
            addAssumeSafe(cls)
            cleanup()

    private enum CanForward:
        """ Possible actions to perform when deciding on a forwarder for a member"""
        case Yes
        case No(whyNot: String)
        case Skip  # for members that never have forwarders

    open class SuspendCompleter extends LazyType, SymbolLoaders.SecondCompleter:
        override def complete(denot: SymDenotation)(using Context): Unit =
            denot.resetFlag(Touched)  # allow one more completion
            ctx.compilationUnit.suspend(i"reset {denot}")

    open def typedAhead(tree: Tree, typed: untpd.Tree => tpd.Tree)(using Context): tpd.Tree =
        """ Typecheck `tree` during completion using `typed`, and remember result in TypedAhead map"""
        xtree = expanded(tree)
        match xtree.getAttachment(TypedAhead):
        case Some(ttree): ttree
        case none:
            ttree = typed(tree)
            if not ttree.isEmpty: xtree.putAttachment(TypedAhead, ttree)
            ttree

    open def typedAheadType(tree: Tree, pt: Type = WildcardType)(using Context): tpd.Tree =
        typedAhead(tree, typer.typedType(_, pt))

    open def typedAheadExpr(tree: Tree, pt: Type = WildcardType)(using Context): tpd.Tree =
        typedAhead(tree, typer.typedExpr(_, pt))

    open def typedAheadAnnotationClass(tree: Tree)(using Context): Symbol =
        match tree:
        case Apply(fn, _): typedAheadAnnotationClass(fn)
        case TypeApply(fn, _): typedAheadAnnotationClass(fn)
        case Select(qual, nme.CONSTRUCTOR): typedAheadAnnotationClass(qual)
        case New(tpt): typedAheadType(tpt).tpe.classSymbol
        case TypedSplice(_):
            sym = tree.symbol
            if sym.isConstructor: sym.owner else: sym

    open def indexConstructor(constr: DefDef, sym: Symbol)(using Context): Unit =
        """ Index the primary constructor of a class, as a part of completing that class.
            This allows the rest of the constructor completion to be deferred,
            which avoids non-cyclic classes failing, e.g. pos/i15177.
        """
        index(constr.leadingTypeParams)
        sym.owner.typeParams.foreach(_.ensureCompleted())
        completeTrailingParamss(constr, sym, indexingCtor = True)
        if Feature.enabled(modularity): constr.termParamss.foreach(_.foreach(setTrackedConstrParam))

    open def moduleValSig(sym: Symbol)(using Context): Type =
        """ The signature of a module valdef.
            This will compute the corresponding module class TypeRef immediately
            without going through the defined type of the ValDef. This is necessary
            to avoid cyclic references involving imports and module val defs.
        """
        clsName = sym.name.moduleClassName

        cls =
            ctx.effectiveScope.lookupAll(clsName).find(_.`is`(ModuleClass)).getOrElse:
                newStubSymbol(ctx.owner, clsName).assertingErrorsReported

        ctx.owner.thisType.select(clsName, cls)

    open def valOrDefDefSig(mdef: ValOrDefDef, sym: Symbol, paramss: List[List[Symbol]], paramFn: Type => Type)(using Context): Type =
        """ The type signature of a ValDef or DefDef
            @param mdef     The definition
            @param sym      Its symbol
            @param paramFn  A wrapping function that produces the type of the
                            defined symbol, given its final return type
        """
        def inferredType = inferredResultType(mdef, sym, paramss, paramFn, WildcardType)

        tptProto =
            match mdef.tpt:
            case (_: untpd.DerivedTypeTree): WildcardType
            case TypeTree(): checkMembersOK(inferredType, mdef.srcPos)
            # We cannot rely on `typedInLambdaTypeTree` since the computed type might not be fully-defined.
            case InLambdaTypeTree(#[isResult =]# True, tpFun):
                tpe =
                    match paramss.runtimeChecked:
                    case TermSymbols(vparams) :: Nil: tpFun(Nil, vparams)
                    case TypeSymbols(tparams) :: Nil: tpFun(tparams, Nil)

                rhsCtx = prepareRhsCtx(ctx.fresh, paramss)
                if (isFullyDefined(tpe, ForceDegree.none)): tpe
                else: typedAheadExpr(mdef.rhs, tpe)(using rhsCtx).tpe
            case TypedSplice(tpt: TypeTree) if not isFullyDefined(tpt.tpe, ForceDegree.none):
                match mdef:
                case (mdef: DefDef) if mdef.name == nme.ANON_FUN:
                    # This case applies if the closure result type contains uninstantiated
                    # type variables. In this case, constrain the closure result from below
                    # by the parameter-capture-avoiding type of the body.
                    rhsType = typedAheadExpr(mdef.rhs, tpt.tpe).tpe
                    # The following part is important since otherwise we might instantiate
                    # the closure result type with a plain functon type that refers
                    # to local parameters. An example where this happens in `dependent-closures.scala`
                    # If the code after `val rhsType` is commented out, this file fails pickling tests.
                    # AVOIDANCE TODO: Follow up why this happens, and whether there
                    # are better ways to achieve this. It would be good if we could get rid of this code.
                    # It seems at least partially redundant with the nesting level checking on TypeVar
                    # instantiation.
                    # It turns out if we fix levels on instantiation we still need this code.
                    # Examples that fail otherwise are pos/scalaz-redux.scala and pos/java-futures.scala.
                    # So fixing levels at instantiation avoids the soundness problem but apparently leads
                    # to type inference problems since it comes too late.
                    if not Config.checkLevelsOnConstraints:
                        termParams =
                            paramss.collect:
                                case TermSymbols(vparams): vparams
                            .flatten

                        hygienicType = TypeOps.avoid(rhsType, termParams)
                        if (not hygienicType.isValueType or not (hygienicType <:< tpt.tpe)):
                            report.error(
                                em"return type {tpt.tpe} of lambda cannot be made hygienic\n                      |it is not a supertype of the hygienic type {hygienicType}",
                                mdef.srcPos
                            )
                #println(i"lifting $rhsType over $termParamss -> $hygienicType = ${tpt.tpe}")
                #println(TypeComparer.explained { implicit ctx => hygienicType <:< tpt.tpe })
                case _: ()
                WildcardType
            case _: WildcardType

        # translate `given T = deferred` to an abstract given with HasDefault flag
        if sym.`is`(Given):
            match mdef.rhs:
            case (rhs: RefTree) if rhs.name == nme.deferred and typedAheadExpr(rhs).symbol == defn.Compiletime_deferred and sym.maybeOwner.`is`(Trait):
                sym.resetFlag(Final)
                sym.setFlag(Deferred | HasDefault)
            case _: ()
        mbrTpe = paramFn(checkSimpleKinded(typedAheadType(mdef.tpt, tptProto)).tpe)
        # Add an erased to the using clause generated from a `: Singleton` context bound
        match mdef.tpt:
        case (tpt: untpd.ContextBoundTypeTree) if mbrTpe.typeSymbol == defn.SingletonClass:
            sym.setFlag(Erased)
            sym.resetFlag(Lazy)
        case _: ()
        if (ctx.explicitNulls and mdef.mods.`is`(JavaDefined)):
            ImplicitNullInterop.nullifyMember(sym, mbrTpe, mdef.mods.isAllOf(JavaEnumValue))
        else: mbrTpe

    # Decides whether we want to run tracked inference on all code, not just
    # code with x.modularity
    private inline val testTrackedInference = False

    open def defDefSig(ddef: DefDef, sym: Symbol, completer: (_: Namer).Completer)(using Context): Type =
        """ The type signature of a DefDef with given symbol"""
        # Beware: ddef.name need not match sym.name if sym was freshened!
        isConstructor = sym.name == nme.CONSTRUCTOR
        # The following 3 lines replace what was previously just completeParams(tparams).
        # But that can cause bad bounds being computed, as witnessed by
        # tests/pos/paramcycle.scala. The problematic sequence is this:
        #   0. Class constructor gets completed.
        #   1. Type parameter CP of constructor gets completed
        #   2. As a first step CP's bounds are set to Nothing..Any.
        #   3. CP's real type bound demands the completion of corresponding type parameter DP
        #      of enclosing class.
        #   4. Type parameter DP has a rhs a DerivedFromParam tree, as installed by
        #      desugar.classDef
        #   5. The completion of DP then copies the current bounds of CP, which are still Nothing..Any.
        #   6. The completion of CP finishes installing the real type bounds.
        # Consequence: CP ends up with the wrong bounds!
        # To avoid this we always complete type parameters of a class before the type parameters
        # of the class constructor, but after having indexed the constructor parameters (because
        # indexing is needed to provide a symbol to copy for DP's completion.
        # With the patch, we get instead the following sequence:
        #   0. Class constructor gets completed.
        #   1. Class constructor parameter CP is indexed.
        #   2. Class parameter DP starts completion.
        #   3. Info of CP is computed (to be copied to DP).
        #   4. CP is completed.
        #   5. Info of CP is copied to DP and DP is completed.
        if not sym.isPrimaryConstructor: index(ddef.leadingTypeParams)
        completedTypeParams = [typedAheadExpr(tparam).symbol for tparam in ddef.leadingTypeParams]
        if completedTypeParams.forall(_.isType):
            completer.setCompletedTypeParams(completedTypeParams.asInstanceOf[List[TypeSymbol]])
        completeTrailingParamss(ddef, sym, indexingCtor = False)

        paramSymss =
            normalizeIfConstructor(
                ddef.paramss.nestedMap(symbolOfTree),
                isConstructor,
                Some(ddef.nameSpan.startPos)
            )

        sym.setParamss(paramSymss)

        def wrapMethType(restpe: Type): Type =
            instantiateDependent(restpe, paramSymss)
            methodType(paramSymss, restpe, ddef.mods.`is`(JavaDefined))

        def wrapRefinedMethType(restpe: Type): Type = wrapMethType(addParamRefinements(restpe, paramSymss))

        def addTrackedIfNeeded(ddef: DefDef, owningSym: Symbol): Unit =
            for params in ddef.termParamss:
                for param in params:
                    psym = symbolOfTree(param)
                    if needsTracked(psym, param, owningSym) and Feature.enabled(modularity):
                        psym.setFlag(Tracked)
                        setParamTrackedWithAccessors(psym, sym.maybeOwner.infoOrCompleter)

        if Feature.enabled(modularity) or testTrackedInference: addTrackedIfNeeded(ddef, sym.maybeOwner)
        if isConstructor:
            # set result type tree to unit, but take the current class as result type of the symbol
            typedAheadType(ddef.tpt, defn.UnitType)
            wrapMethType(effectiveResultType(sym, paramSymss))
        else:
            paramFn =
                if Feature.enabled(Feature.modularity) and sym.isAllOf(Given | Method): wrapRefinedMethType
                else: wrapMethType

            valOrDefDefSig(ddef, sym, paramSymss, paramFn)
    end defDefSig

    open def completeTrailingParamss(ddef: DefDef, sym: Symbol, indexingCtor: Boolean)(using Context): Unit =
        """ Complete the trailing parameters of a DefDef,
            as a part of indexing the primary constructor or
            as a part of completing a DefDef, including the primary constructor.
        """
        # A map from context-bounded type parameters to associated evidence parameter names
        witnessNamesOfParam = mutable.Map.empty[TypeDef, List[TermName]]
        if not ddef.name.`is`(DefaultGetterName) and not sym.`is`(Synthetic) and (indexingCtor or not sym.isPrimaryConstructor):
            for params in ddef.paramss:
                for case (tdef: TypeDef) in params:
                    for case WitnessNamesAnnot(ws) in tdef.mods.annotations: witnessNamesOfParam(tdef) := ws

        def allParamsSeen(wnames: List[TermName], prevParams: Set[Name]) =
            """ Is each name in `wnames` defined somewhere in the previous parameters?"""
            (wnames.toSet[Name] -- prevParams).isEmpty

        def completeParams(params: List[MemberDef])(using Context): Unit =
            """ Enter and typecheck parameter list.
                Once all witness parameters for a context bound are seen, create a
                context bound companion for it.
            """
            if indexingCtor or not sym.isPrimaryConstructor: index(params)
            var prevParams := Set.empty[Name]
            for param in params:
                if not indexingCtor: typedAheadExpr(param)
                prevParams += param.name
                for (tdef, wnames) in witnessNamesOfParam:
                    if wnames.contains(param.name) and allParamsSeen(wnames, prevParams):
                        addContextBoundCompanionFor(symbolOfTree(tdef), wnames, params.map(symbolOfTree))

        ddef.trailingParamss.foreach(completeParams)
    end completeTrailingParamss

    private def setParamTrackedWithAccessors(psym: Symbol, ownerTpe: Type)(using Context): Unit =
        for acc in ownerTpe.decls.lookupAll(psym.name):
            if acc.`is`(ParamAccessor):
                acc.resetFlag(PrivateLocal)
                psym.setFlag(Tracked)
                acc.setFlag(Tracked)

    open def needsTracked(psym: Symbol, param: ValDef, owningSym: Symbol)(using Context) =
        """ `psym` needs an inferred tracked if
              - it is a val parameter of a class or
                an evidence parameter of a context bound witness, and
              - its type contains an abstract type member.
        """
        lazy val accessorSyms = maybeParamAccessors(owningSym, psym)

        def infoDontForceAnnots =
            match psym.infoOrCompleter:
            case (completer: Completer): completer.typeSigOnly(psym)
            case tpe: tpe

        not psym.`is`(Tracked) and psym.isTerm and (owningSym.isClass or owningSym.isAllOf(Given | Method)) and accessorSyms.forall(not _.`is`(Mutable)) and (param.hasAttachment(desugar.ContextBoundParam) or accessorSyms.exists(not _.isOneOf(PrivateLocal)))
        and infoDontForceAnnots.abstractTypeMembers.nonEmpty
    end needsTracked

    private def maybeParamAccessors(owner: Symbol, sym: Symbol)(using Context): List[Symbol] =
        match owner.infoOrCompleter:
        case (info: ClassInfo): info.decls.lookupAll(sym.name).filter(d => d.`is`(ParamAccessor)).toList
        case _: List(sym)

    open def setTrackedConstrParam(param: ValDef)(using Context): Unit =
        """ Under x.modularity, set every context bound evidence parameter or public
            using parameter of a class to be tracked, provided it has a type that has
            an abstract type member. Reset private and local flags so that the
            parameter becomes a `val`.
        """
        sym = symbolOfTree(param)
        match sym.maybeOwner.maybeOwner.infoOrCompleter:
        case (info: ClassInfo) if needsTracked(sym, param, sym.maybeOwner.maybeOwner):
            typr.println:
                i"set tracked {param}, {sym}: {sym.info} containing {sym.info.memberNames(abstractTypeNameFilter).toList}"
            setParamTrackedWithAccessors(sym, info)
        case _: ()

    open def inferredResultType(mdef: ValOrDefDef, sym: Symbol, paramss: List[List[Symbol]], paramFn: Type => Type, fallbackProto: Type)(using Context): Type =
        var isTracked: Boolean := sym.`is`(Tracked)
        """ Is this member tracked? This is true if it is marked as `tracked` or if
            it overrides a `tracked` member. To account for the later, `isTracked`
            is overridden to `true` as a side-effect of computing `inherited`.
        """

        inherited =
            """ A type for this definition that might be inherited from elsewhere:
                If this is a setter parameter, the corresponding getter type.
                If this is a class member, the conjunction of all result types
                of overridden methods.
                NoType if neither case holds.
            """
            if (sym.owner.isTerm): NoType
            else:
                # TODO: Look only at member of supertype instead?
                lazy val schema = paramFn(WildcardType)
                site = sym.owner.thisType
                bcs = sym.owner.info.baseClasses
                if bcs.isEmpty:
                    assert(ctx.reporter.errorsReported)
                    NoType
                else:
                    bcs.tail.foldLeft(NoType: Type): (tp, cls) =>
                        def instantiatedResType(info: Type, paramss: List[List[Symbol]]): Type =
                            match info:
                            case (info: PolyType):
                                match paramss:
                                case TypeSymbols(tparams) :: paramss1 if info.paramNames.length == tparams.length:
                                    instantiatedResType(info.instantiate(tparams.map(_.typeRef)), paramss1)
                                case _: NoType
                            case (info: MethodType):
                                match paramss:
                                case TermSymbols(vparams) :: paramss1 if info.paramNames.length == vparams.length:
                                    instantiatedResType(info.instantiate(vparams.map(_.termRef)), paramss1)
                                case _: NoType
                            case _: if paramss.isEmpty: info.widenExpr else: NoType

                        iDenot = cls.info.nonPrivateDecl(sym.name).matchingDenotation(site, schema, sym.targetName)
                        iSym = iDenot.symbol
                        if iSym.`is`(Tracked): isTracked := True
                        iRawInfo = iDenot.info
                        iResType = instantiatedResType(iRawInfo, paramss).asSeenFrom(site, cls)
                        if (iResType.exists):
                            typr.println(i"using inherited type for {mdef.name}; raw: {iRawInfo}, inherited: {iResType}")
                        tp & iResType
        end inherited

        def defaultParamType =
            """ If this is a default getter, the type of the corresponding method parameter,
                otherwise NoType.
            """
            match sym.name:
            case DefaultGetterName(original, idx):
                val meth: Denotation =
                    if (original.isConstructorName and (sym.owner.`is`(ModuleClass))):
                        sym.owner.companionClass.info.decl(nme.CONSTRUCTOR)
                    else: ctx.defContext(sym).denotNamed(original)

                def paramProto(paramss: List[List[Type]], idx: Int): Type =
                    match paramss:
                    case params :: paramss1:
                        if (idx < params.length): params(idx) else: paramProto(paramss1, idx - params.length)
                    case nil: NoType

                defaultAlts = meth.altsWith(_.hasDefaultParams)
                if (defaultAlts.length == 1): paramProto(defaultAlts.head.info.widen.paramInfoss, idx) else: NoType
            case _: NoType

        def expectedDefaultArgType =
            """ The expected type for a default argument. This is normally the `defaultParamType`
                with references to internal parameters replaced by wildcards. This replacement
                makes it possible that the default argument can have a more specific type than the
                parameter. For instance, we allow

                    class C[A](a: A) { def copy[B](x: B = a): C[B] = C(x) }

                However, if the default parameter type is a context function type, we
                have to make sure that wildcard types do not leak into the implicitly
                generated closure's result type. Test case is pos/i12019.scala. If there
                would be a leakage with the wildcard approximation, we pick the original
                default parameter type as expected type.
            """
            originalTp = defaultParamType
            # assert TypevarsMissContext so that TyperState does not leak into approximation
            # We approximate precisely because we want to unlink the type variable. Test case is i18795.scala.
            approxTp = withMode(Mode.TypevarsMissContext)(wildApprox(originalTp))
            match approxTp.stripPoly:
            case defn.ContextFunctionType(_, resType) as atp if not defn.isNonRefinedFunction(atp) or resType.existsPart(_.isInstanceOf[WildcardType], StopAt.Static, forceLazy = False):  # in this case `resType` is lying, gives us only the non-dependent upper bound
                originalTp
            case _: approxTp

        var rhsCtx := ctx.fresh.addMode(Mode.InferringReturnType)
        if sym.isInlineMethod: rhsCtx := rhsCtx.addMode(Mode.InlineableBody)
        if sym.`is`(ExtensionMethod): rhsCtx := rhsCtx.addMode(Mode.InExtensionMethod)
        rhsCtx := prepareRhsCtx(rhsCtx, paramss)

        def typedAheadRhs(pt: Type) =
            CyclicReference.trace(i"type the right hand side of {sym} since no explicit type was given"):
                PrepareInlineable.dropInlineIfError(sym, typedAheadExpr(mdef.rhs, pt)(using rhsCtx))

        def rhsType =
            # For default getters, we use the corresponding parameter type as an
            # expected type but we run it through `wildApprox` to allow default
            # parameters like in `def mkList[T](value: T = 1): List[T]`.
            defaultTp = defaultParamType
            pt = inherited.orElse(expectedDefaultArgType).orElse(fallbackProto).widenExpr
            tp = typedAheadRhs(pt).tpe
            if (defaultTp `eq` pt) and (tp `frozen_<:<` defaultTp):
                # See i21558, the default argument new A(1.0) is of type A[?T]
                # With an uninterpolated, invariant ?T type variable.
                # So before we return the default getter parameter type (A[? <: Double])
                # we want to force ?T to instantiate, so its poly is removed from the constraint
                isFullyDefined(tp, ForceDegree.all)
                # When possible, widen to the default getter parameter type to permit a
                # larger choice of overrides (see `default-getter.scala`).
                # For justification on the use of `@uncheckedVariance`, see
                # `default-getter-variance.scala`.
                AnnotatedType(defaultTp, Annotation(defn.UncheckedVarianceAnnot, sym.span))
            else:
                inline def isJavaEnumValue =
                    match tp:
                    case (tp: TermRef): tp.termSymbol.isAllOf(JavaDefined | Enum)
                    case _: False

                # don't strip @uncheckedVariance annot for default getters
                match TypeOps.simplify(tp.widenTermRefExpr, if defaultTp.exists: TypeOps.SimplifyKeepUnchecked() else: None):
                # For final members pointing to Java enum values, preserve the singleton type. See i24750.
                case _ if sym.`is`(Final) and isJavaEnumValue: tp
                case (ctp: ConstantType) if sym.isInlineVal: ctp
                case tp if isTracked: tp
                case tp: TypeComparer.widenInferred(tp, pt, Widen.Unions)

        # Replace aliases to Unit by Unit itself. If we leave the alias in
        # it would be erased to BoxedUnit.
        def dealiasIfUnit(tp: Type) = if (tp.isRef(defn.UnitClass)): defn.UnitType else: tp
        def cookedRhsType = dealiasIfUnit(rhsType)
        def lhsType = fullyDefinedType(cookedRhsType, "right-hand side", mdef.srcPos).deskolemized
        #if (sym.name.toString == "y") println(i"rhs = $rhsType, cooked = $cookedRhsType")
        if (inherited.exists): if sym.isInlineVal or isTracked: lhsType else: inherited
        else:
            if (sym.`is`(Implicit)):
                match mdef:
                case (_: DefDef): missingType(sym, "result ")
                case (_: ValDef) if sym.owner.isType: missingType(sym, "")
                case _: ()
            lhsType `orElse` WildcardType
    end inferredResultType

    open def prepareRhsCtx(rhsCtx: FreshContext, paramss: List[List[Symbol]])(using Context): FreshContext =
        """ Prepare a GADT-aware context used to type the RHS of a ValOrDefDef."""
        typeParams =
            paramss.collect:
                case TypeSymbols(tparams): tparams
            .flatten

        if typeParams.nonEmpty:
            # we'll be typing an expression from a polymorphic definition's body,
            # so we must allow constraining its type parameters
            # compare with typedDefDef, see tests/pos/gadt-inference.scala
            rhsCtx.setFreshGADTBounds
            rhsCtx.gadtState.addToConstraint(typeParams)
        rhsCtx
