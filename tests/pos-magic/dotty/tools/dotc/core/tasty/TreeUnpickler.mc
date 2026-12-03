# package dotty.tools
# package dotc
# package core
# package tasty
from .TypeErrors import CyclicReference, UnpicklingError
from .Comments import docCtx
from .Contexts import *
from .Symbols import *
from .Types import *
from .Scopes import *
from .SymDenotations import *
from .Denotations import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .Flags import *
from .Constants import *
from .Annotations import *
from .NameKinds import *
from .NamerOps import *
from .ContextOps import *
from .Variances import Invariant
from .TastyUnpickler import NameTable
from .typer import ConstFold
from .typer.Checking import checkNonCyclic
from .typer.Nullables import *
from .util.Spans import *
from .util import SourceFile, Property
from .ast import Trees, tpd, untpd
from .Trees import *
from .Decorators import *
from .config import Feature
from .quoted import QuotePatterns
from .dotty.tools.tasty import TastyBuffer, TastyReader
from .TastyBuffer import *
from scala.annotation import switch, tailrec
from scala.collection.mutable import ListBuffer
from scala.collection import mutable
from scala.util.control import NonFatal
from .config.Printers import pickling
from .dotty.tools.tasty.TastyFormat import *
from .dotty.tools.tasty.besteffort.BestEffortTastyFormat import ERRORtype
from scala.annotation import constructorOnly
from scala.annotation.internal import sharable
from scala.compiletime import uninitialized

open class TreeUnpickler(reader: TastyReader, nameAtRef: NameTable, compilationUnitInfo: CompilationUnitInfo, posUnpicklerOpt: Option[PositionUnpickler], commentUnpicklerOpt: Option[CommentUnpickler], isBestEffortTasty: Boolean = False):
    """ Unpickler for typed trees
        @param reader              the reader from which to unpickle
        @param compilationUnitInfo  the compilation unit info of the TASTy
        @param posUnpicklerOpt     the unpickler for positions, if it exists
        @param commentUnpicklerOpt the unpickler for comments, if it exists
        @param attributeUnpicklerOpt the unpickler for attributes, if it exists
        @param isBestEffortTasty   decides whether to unpickle as a Best Effort TASTy
    """
    from .TreeUnpickler import *
    from .tpd import *

    private val symAtAddr = mutable.Map.empty[Addr, Symbol]
    """ A map from addresses of definition entries to the symbols they define"""

    private def addrOfSymbol(sym: Symbol): Option[Addr] =
        symAtAddr.iterator.collectFirst:
            case (addr, s) if s == sym: addr

    private def locatedSymbol(sym: Symbol)(using Context): String =
        match addrOfSymbol(sym):
        case Some(addr): i"local {sym} @ {addr.index}"
        case `None`: i"external {sym}"

    private val treeAtAddr = mutable.Map.empty[Addr, Tree]
    """ A temporary map from addresses of definition entries to the trees they define.
        Used to remember trees of symbols that are created by a completion. Emptied
        once the tree is inlined into a larger tree.
    """

    private val typeAtAddr = mutable.Map.empty[Addr, Type]
    """ A map from addresses of type entries to the types they define.
        Currently only populated for types that might be recursively referenced
        from within themselves (i.e. RecTypes, LambdaTypes).
    """

    private var rootOwner: Symbol := NoSymbol
    """ If this is a pickled quote, the owner of the quote, otherwise NoSymbol."""

    private var roots: Set[SymDenotation] := uninitialized
    """ The root symbol denotation which are defined by the Tasty file associated with this
        TreeUnpickler. Set by `enterTopLevel`.
    """

    private var seenRoots: Set[Symbol] := Set.empty
    """ The root symbols that are defined in this Tasty file. This
        is a subset of `roots.map(_.symbol)`.
    """

    private var ownerTree: OwnerTree := uninitialized
    """ The root owner tree. See `OwnerTree` class definition. Set by `enterTopLevel`."""

    private val attributes: Attributes = compilationUnitInfo.tastyInfo.get.attributes
    """ TASTy attributes"""

    private val withCaptureChecks: Boolean = attributes.captureChecked
    """ Was unpickled class compiled with capture checks?"""

    private val unpicklingScala2Library = attributes.scala2StandardLibrary

    # TODO Use this to tag the symbols of this dependency as compiled with explicit nulls (see use of unpicklingScala2Library).
    private val explicitNulls = attributes.explicitNulls
    """ This dependency was compiled with explicit nulls enabled"""

    private val unpicklingJava = attributes.isJava
    private val isOutline = attributes.isOutline
    private val isMagic = attributes.isMagic
    private def registerSym(addr: Addr, sym: Symbol) = symAtAddr(addr) := sym

    open def enter(roots: Set[SymDenotation])(using Context): Unit =
        """ Enter all toplevel classes and objects into their scopes
            @param roots          a set of SymDenotations that should be overwritten by unpickling
        """
        self.roots := roots
        rdr = new TreeReader(reader).fork
        ownerTree := new OwnerTree(NoAddr, 0, rdr.fork, reader.endAddr)
        if (rdr.isTopLevel): rdr.indexStats(reader.endAddr)

    open def unpickle(mode: UnpickleMode)(using Context): List[Tree] =
        """ The unpickled trees"""
        if mode != UnpickleMode.TopLevel: rootOwner := ctx.owner
        assert(roots != None, "unpickle without previous enterTopLevel")
        rdr = new TreeReader(reader)
        match mode:
        case UnpickleMode.TopLevel: rdr.readTopLevel()
        case UnpickleMode.Term: rdr.readTree() :: Nil
        case UnpickleMode.TypeTree: rdr.readTpt() :: Nil

    open class Completer(reader: TastyReader)(using @constructorOnly _ctx: Context) extends LazyType, CompleterWithCleanup:
        from .reader import *
        open val owner = ctx.owner
        open val mode = ctx.mode
        open val source = ctx.source

        open def complete(denot: SymDenotation)(using Context): Unit =
            def where =
                f = denot.symbol.associatedFile
                if f == None: "" else: s" in {f}"

            treeAtAddr(currentAddr) :=
                CyclicReference.trace(i"read the definition of {denot.symbol}{where}"):
                    try:
                        atPhaseBeforeTransforms:
                            new TreeReader(reader).readIndexedDef()(using ctx.withOwner(owner).withModeBits(mode).withSource(source))
                    except Throwable as _ex_ :
                        match _ex_ :
                        case (ex: CyclicReference): raise ex
                        case NonFatal(ex) if not ex.isInstanceOf[RecursionOverflow]: raise UnpicklingError(denot, where, ex)
                        case _: raise
                    finally: cleanup()

    open class TreeReader(open val reader: TastyReader):
        from .reader import *
        open def forkAt(start: Addr): TreeReader = new TreeReader(subReader(start, endAddr))
        open def fork: TreeReader = forkAt(currentAddr)
        open def skipParentTree(tag: Int): Unit = if tag == SPLITCLAUSE: () else: skipTree(tag)
        open def skipParentTree(): Unit = skipParentTree(readByte())

        open def skipTree(tag: Int): Unit =
            if (tag >= firstLengthTreeTag): goto(readEnd())
            else if (tag >= firstNatASTTreeTag):
                readNat()
                skipTree()
            else if (tag >= firstASTTreeTag): skipTree()
            else if (tag >= firstNatTreeTag): readLongInt()

        open def skipTree(): Unit = skipTree(readByte())

        open def skipParams(): Unit =
            while:
                tag = nextByte
                tag == PARAM or tag == TYPEPARAM or tag == EMPTYCLAUSE or tag == SPLITCLAUSE
            : skipTree()

        open def scanTree(buf: ListBuffer[OwnerTree], mode: MemberDefMode = AllDefs): Unit =
            """ Record all directly nested definitions and templates in current tree
                as `OwnerTree`s in `buf`.
                A complication concerns member definitions. These are lexically nested in a
                Template node, but need to be listed separately in the OwnerTree of the enclosing class
                in order not to confuse owner chains.
            """
            start = currentAddr
            tag = readByte()
            match tag:
            case VALDEF | DEFDEF | TYPEDEF | TYPEPARAM | PARAM | TEMPLATE:
                end = readEnd()
                for i in 0 `until` numRefs(tag): readNat()
                if (tag == TEMPLATE):
                    # Read all member definitions now, whereas non-members are children of
                    # template's owner tree.
                    nonMemberReader = fork
                    scanTrees(buf, end, MemberDefsOnly)
                    buf += new OwnerTree(start, tag, nonMemberReader, end)
                else if (mode != NoMemberDefs): buf += new OwnerTree(start, tag, fork, end)
                goto(end)
            case tag:
                if (mode == MemberDefsOnly): skipTree(tag)
                else if (tag >= firstLengthTreeTag):
                    end = readEnd()
                    nrefs = numRefs(tag)
                    if (nrefs < 0):
                        for i in nrefs `until` 0: scanTree(buf)
                        goto(end)
                    else:
                        for i in 0 `until` nrefs: readNat()
                        if (tag == BIND):
                            # a Bind is never the owner of anything, so we set `end = start`
                            buf += new OwnerTree(start, tag, fork, end = start)
                        scanTrees(buf, end)
                else if (tag >= firstNatASTTreeTag):
                    readNat()
                    scanTree(buf)
                else if (tag >= firstASTTreeTag): scanTree(buf)
                else if (tag >= firstNatTreeTag): readLongInt()

        open def scanTrees(buf: ListBuffer[OwnerTree], end: Addr, mode: MemberDefMode = AllDefs): Unit =
            """ Record all directly nested definitions and templates between current address and `end`
                as `OwnerTree`s in `buf`
            """
            while (currentAddr.index < end.index): scanTree(buf, mode)
            assert(currentAddr.index == end.index)

        open def nextUnsharedTag: Int =
            """ The next tag, following through SHARED tags"""
            tag = nextByte
            if (tag == SHAREDtype or tag == SHAREDterm):
                lookAhead = fork
                lookAhead.reader.readByte()
                forkAt(lookAhead.reader.readAddr()).nextUnsharedTag
            else: tag

        open def readName(): TermName = nameAtRef(readNat())

        open def isCompactAnnotTypeTag(tag: Int): Boolean =
            """ Can `tag` start a type argument of a CompactAnnotation?"""
            match tag:
            case APPLIEDtype | SHAREDtype | TYPEREF | TYPEREFdirect | TYPEREFsymbol | TYPEREFin: True
            case _: False

        # ------ Reading types -----------------------------------------------------

        open def readParamNamesAndMods(end: Addr): (List[Name], FlagSet) =
            """ Read names in an interleaved sequence of types/bounds and (parameter) names,
                possibly followed by a sequence of modifiers.
            """
            names =
                collectWhile(currentAddr != end and not isModifierTag(nextByte)):
                    skipTree()
                    readName()

            var mods := EmptyFlags
            while currentAddr != end:
                #[ avoid boxing the mods ]# match readByte():
                case IMPLICIT: mods |= Implicit
                case GIVEN: mods |= Given
            (names, mods)

        open def readParamTypes[T <: Type](n: Int)(using Context): List[T] =
            """ Read `n` parameter types or bounds which are interleaved with names"""
            if n == 0: Nil
            else:
                t = readType().asInstanceOf[T]
                readNat()  # skip name
                t :: readParamTypes(n - 1)

        open def readSymRef()(using Context): Symbol = symbolAt(readAddr())
        """ Read reference to definition and return symbol created at that definition"""

        open def symbolAt(addr: Addr)(using Context): Symbol =
            """ The symbol at given address; create a new one if none exists yet"""
            match symAtAddr.get(addr):
            case Some(sym): sym
            case `None`:
                sym = forkAt(addr).createSymbol()(using ctx.withOwner(ownerTree.findOwner(addr)))
                report.log(i"forward reference to {sym}")
                sym

        open def symbolAtCurrent()(using Context): Symbol =
            """ The symbol defined by current definition"""
            match symAtAddr.get(currentAddr):
            case Some(sym):
                assert(
                    ctx.owner == sym.owner,
                    i"owner discrepancy for {locatedSymbol(sym)}, expected: {locatedSymbol(ctx.owner)}, found: {locatedSymbol(sym.owner)}"
                )
                sym
            case `None`: createSymbol()

        open def readConstant(tag: Int)(using Context): Constant =
            match (tag: @switch):
            case UNITconst: Constant(())
            case TRUEconst: Constant(True)
            case FALSEconst: Constant(False)
            case BYTEconst: Constant(readInt().toByte)
            case SHORTconst: Constant(readInt().toShort)
            case CHARconst: Constant(readNat().toChar)
            case INTconst: Constant(readInt())
            case LONGconst: Constant(readLongInt())
            case FLOATconst: Constant(java.lang.Float.intBitsToFloat(readInt()))
            case DOUBLEconst: Constant(java.lang.Double.longBitsToDouble(readLongInt()))
            case STRINGconst: Constant(readName().toString)
            case NULLconst: Constant(None)
            case CLASSconst: Constant(readType())

        open def readType()(using Context): Type =
            """ Read a type"""
            start = currentAddr
            tag = readByte()
            pickling.println(s"reading type {astTagToString(tag)} at {start}, {ctx.source}")

            def registeringType[T](tp: Type, op: => T): T =
                typeAtAddr(start) := tp
                op

            def readLengthType(): Type =
                end = readEnd()

                def readMethodic[N <: Name, PInfo <: Type, LT <: LambdaType](companionOp: FlagSet => LambdaTypeCompanion[N, PInfo, LT], nameMap: Name => N): LT =
                    result =
                        typeAtAddr.getOrElse(start, local:
                            nameReader = fork
                            nameReader.skipTree()  # skip result
                            paramReader = nameReader.fork
                            val (paramNames, mods) = nameReader.readParamNamesAndMods(end)
                            companionOp(mods)(paramNames.map(nameMap))(
                                pt => registeringType(pt, paramReader.readParamTypes[PInfo](paramNames.length)),
                                pt => readType()
                            )
                        )

                    goto(end)
                    result.asInstanceOf[LT]

                def readVariances(tp: Type): Type =
                    match tp:
                    case (tp: HKTypeLambda) if currentAddr != end:
                        vs =
                            until(end):
                                match readByte():
                                case STABLE: Invariant
                                case COVARIANT: Covariant
                                case CONTRAVARIANT: Contravariant

                        tp.withVariances(vs)
                    case _: tp

                result =
                    match (tag: @switch):
                    case TERMREFin:
                        var sname := readName()
                        prefix = readType()
                        owner = readType()
                        match sname:
                        case SignedName(name, sig, target):
                            TermRef(prefix, name, owner.decl(name).atSignature(sig, target).asSeenFrom(prefix))
                        case name: TermRef(prefix, name, owner.decl(name).asSeenFrom(prefix))
                    case TYPEREFin:
                        name = readName().toTypeName
                        prefix = readType()
                        def pre = if TypeOps.isLegalPrefix(prefix): prefix else: QualSkolemType(prefix)
                        space = readType()
                        match space.decl(name):
                        case (symd: SymDenotation) if prefix.isArgPrefixOf(symd.symbol): TypeRef(pre, symd.symbol)
                        case _: TypeRef(prefix, name, space.decl(name).asSeenFrom(prefix))
                    case REFINEDtype:
                        var name: Name := readName()
                        parent = readType()
                        if nextUnsharedTag == TYPEBOUNDS: name := name.toTypeName
                        RefinedType(parent, name, readType().curryPolyFunction(parent.typeSymbol))
                    # Note that the lambda "rt => ..." is not equivalent to a wildcard closure!
                    # Eta expansion of the latter puts readType() out of the expression.
                    case APPLIEDtype: readType().appliedTo(until(end)(readType()))
                    case TYPEBOUNDS:
                        lo = readType()
                        if nothingButMods(end): AliasingBounds(readVariances(lo))
                        else:
                            hi = readVariances(readType())
                            createNullableTypeBounds(lo, hi)
                    case ANNOTATEDtype:
                        parent = readType()
                        ann = if isCompactAnnotTypeTag(nextByte): CompactAnnotation(readType()) else: Annotation(readTree())
                        AnnotatedType(parent, ann)
                    case ANDtype: AndType(readType(), readType())
                    case ORtype: OrType(readType(), readType(), soft = False)
                    case SUPERtype: SuperType(readType(), readType())
                    case MATCHtype: MatchType(readType(), readType(), until(end)(readType()))
                    case MATCHCASEtype: defn.MatchCaseClass.typeRef.appliedTo(readType(), readType())
                    case POLYtype: readMethodic(_ => PolyType, _.toTypeName)
                    case METHODtype:
                        def methodTypeCompanion(mods: FlagSet): MethodTypeCompanion =
                            if mods.`is`(Implicit): ImplicitMethodType
                            else if mods.`is`(Given): ContextualMethodType
                            else: MethodType

                        readMethodic(methodTypeCompanion, _.toTermName)
                    case TYPELAMBDAtype: readMethodic(_ => HKTypeLambda, _.toTypeName)
                    case PARAMtype:
                        match readTypeRef():
                        case (binder: LambdaType): binder.paramRefs(readNat())
                    case FLEXIBLEtype: FlexibleType(readType())
                    case _ if isBestEffortTasty:
                        goto(end)
                        new PreviousErrorType

                assert(currentAddr == end, s"{start} {currentAddr} {end} {astTagToString(tag)}")
                result

            def readSimpleType(): Type =
                match (tag: @switch):
                case TYPEREFdirect | TERMREFdirect: NamedType(NoPrefix, readSymRef())
                case TYPEREFsymbol | TERMREFsymbol: readSymNameRef()
                case TYPEREFpkg: readPackageRef().moduleClass.typeRef
                case TERMREFpkg: readPackageRef().termRef
                case TYPEREF:
                    name = readName().toTypeName
                    pre = readType()
                    if unpicklingJava and name == tpnme.Object and (pre.termSymbol `eq` defn.JavaLangPackageVal):
                        defn.FromJavaObjectType
                    else: TypeRef(pre, name)
                case TERMREF:
                    sname = readName()
                    prefix = readType()
                    match sname:
                    case SignedName(name, sig, target):
                        TermRef(prefix, name, prefix.member(name).atSignature(sig, target))
                    case name: TermRef(prefix, name)
                case THIS: ThisType.raw(readType().asInstanceOf[TypeRef])
                case RECtype:
                    match typeAtAddr.get(start):
                    case Some(tp):
                        skipTree(tag)
                        tp
                    case `None`: RecType(rt => registeringType(rt, readType()))
                case RECthis: readTypeRef().asInstanceOf[RecType].recThis
                case SHAREDtype:
                    ref = readAddr()
                    typeAtAddr.getOrElseUpdate(ref, forkAt(ref).readType())
                case BYNAMEtype: ExprType(readType())
                case ERRORtype:
                    if isBestEffortTasty: new PreviousErrorType
                    else: raise new Error(s"Illegal ERRORtype in non Best Effort TASTy file")
                case _: ConstantType(readConstant(tag))

            if (tag < firstLengthTreeTag): readSimpleType() else: readLengthType()

        private def readSymNameRef()(using Context): Type =
            sym = readSymRef()
            prefix = readType()
            res = NamedType(prefix, sym)
            match prefix:
            case (prefix: ThisType) if (prefix.cls `eq` sym.owner) and not sym.`is`(Opaque):
                res.withDenot(sym.denot)
            # without this precaution we get an infinite cycle when unpickling pos/extmethods.scala
            # the problem arises when a self type of a trait is a type parameter of the same trait.
            case _: res

        private def readPackageRef()(using Context): TermSymbol =
            name = readName()
            if (name == nme.ROOT or name == nme.ROOTPKG): defn.RootPackage
            else if (name == nme.EMPTY_PACKAGE): defn.EmptyPackageVal
            else: requiredPackage(name)

        open def readTypeRef(): Type = typeAtAddr(readAddr())
        open def readTreeRef()(using Context): TermRef = readType().asInstanceOf[TermRef]
        # ------ Reading definitions -----------------------------------------------------

        private def nothingButMods(end: Addr): Boolean = currentAddr == end or isModifierTag(nextByte)
        private def localContext(owner: Symbol)(using Context) = ctx.fresh.setOwner(owner)

        private def inlinedTreeContext(owner: Symbol)(using Context): Context =
            """ The context for reading trees that are inlined elsewhere: inline method bodies and the stats of
                inline traits. They need positions and the unit's source, which the ambient context may lack.
                ReadPositions comes first, as sourceChangeContext needs it to find the source path.
            """
            sourceChangeContext(Addr(0))(using localContext(owner).addMode(Mode.ReadPositions))

        private def normalizeFlags(tag: Int, givenFlags: FlagSet, name: Name, isAbsType: Boolean, rhsIsEmpty: Boolean)(using Context): FlagSet =
            lacksDefinition =
                rhsIsEmpty and name.isTermName and not name.isConstructorName and not givenFlags.isOneOf(TermParamOrAccessor)
                or isAbsType

            var flags := givenFlags
            if (lacksDefinition and tag != PARAM): flags |= Deferred
            if (tag == DEFDEF): flags |= Method
            if (givenFlags.`is`(Module)):
                flags |= (if (tag == VALDEF): ModuleValCreationFlags else: ModuleClassCreationFlags)
            if flags.`is`(Enum, butNot = Method) and name.isTermName: flags |= StableRealizable
            if name.isTypeName:
                if withCaptureChecks: flags |= CaptureChecked
                if isMagic: flags |= Magic
            if (ctx.owner.isClass):
                if (tag == TYPEPARAM): flags |= Param
                else if (tag == PARAM):
                    flags |= ParamAccessor
                    if (not rhsIsEmpty): #[ param alias ]# flags |= Method
            else if (isParamTag(tag)): flags |= Param
            flags

        open def isAbstractType(name: Name)(using Context): Boolean =
            match nextByte:
            case SHAREDtype:
                lookAhead = fork
                lookAhead.reader.readByte()
                sharedReader = forkAt(lookAhead.reader.readAddr())
                sharedReader.isAbstractType(name)
            case LAMBDAtpt:
                rdr = fork
                rdr.reader.readByte()  # tag
                rdr.reader.readNat()  # length
                rdr.skipParams()  # tparams
                rdr.isAbstractType(name)
            case TYPEBOUNDS:
                rdr = fork
                rdr.reader.readByte()  # tag
                end = rdr.reader.readEnd()
                rdr.skipTree()  # alias, or lower bound
                res = not rdr.nothingButMods(end)
                #if !res then println(i"NOT ABSTRACT $name, ${rdr.reader.nextByte}")
                res
            case TYPEBOUNDStpt: True
            case _: False

        open def createSymbol()(using Context): Symbol =
            """ Create symbol of definition node and enter in symAtAddr map
                @return  the created symbol
            """
            match nextByte:
            case VALDEF | DEFDEF | TYPEDEF | TYPEPARAM | PARAM: createMemberSymbol()
            case BIND: createBindSymbol()
            case TEMPLATE:
                localDummy = newLocalDummy(ctx.owner)
                registerSym(currentAddr, localDummy)
                localDummy
            case tag: raise new Error(s"illegal createSymbol at {currentAddr}, tag = {tag}")

        private def createBindSymbol()(using Context): Symbol =
            start = currentAddr
            tag = readByte()
            end = readEnd()
            var name: Name := readName()
            if nextUnsharedTag == TYPEBOUNDS: name := name.toTypeName
            typeReader = fork

            completer =
                new LazyType:
                    def complete(denot: SymDenotation)(using Context) = denot.info := typeReader.readType()

            sym = newSymbol(ctx.owner, name, Flags.Case, completer, coord = coordAt(start))
            registerSym(start, sym)
            sym

        open def createMemberSymbol()(using Context): Symbol =
            """ Create symbol of member definition or parameter node and enter in symAtAddr map
                @return  the created symbol
            """
            start = currentAddr
            tag = readByte()
            end = readEnd()

            val name: Name =
                n = readName()
                if tag == TYPEDEF or tag == TYPEPARAM: n.toTypeName else: n

            skipParams()
            ttag = nextUnsharedTag
            isAbsType = isAbstractType(name)
            isClass = ttag == TEMPLATE
            templateStart = currentAddr
            skipTree()  # tpt
            rhsStart = currentAddr
            rhsIsEmpty = nothingButMods(end)
            if (not rhsIsEmpty): skipTree()
            annotFns = ListBuffer.empty[Symbol => Annotation]
            givenFlags0 = readModifiers(end, annotFns)
            privateWithin = lastPrivateWithin

            givenFlags =
                if isClass and unpicklingScala2Library: givenFlags0 | Scala2x | Scala2Tasty
                else if unpicklingJava: givenFlags0 | JavaDefined
                else: givenFlags0

            pickling.println:
                i"creating symbol {name} at {start} with flags {givenFlags.flagsString}, isAbsType = {isAbsType}, {ttag}"
            flags = normalizeFlags(tag, givenFlags, name, isAbsType, rhsIsEmpty)

            def adjustIfModule(completer: LazyType) =
                if (flags.`is`(Module)): adjustModuleCompleter(completer, name) else: completer

            coord = coordAt(start)

            sym =
                match roots.find(root => root.exists and (root.owner `eq` ctx.owner) and root.name == name):
                case Some(rootd):
                    pickling.println(i"overwriting {rootd.symbol} # {rootd.hashCode}")
                    rootd.symbol.coord := coord
                    rootd.info :=
                        adjustIfModule:
                            class _anonymous_ extends Completer(subReader(start, end)), SymbolLoaders.SecondCompleter
                            _anonymous_()
                    rootd.flags := flags &~ Touched  # allow one more completion
                    rootd.setPrivateWithin(privateWithin)
                    seenRoots += rootd.symbol
                    rootd.symbol
                case _:
                    completer = adjustIfModule(new Completer(subReader(start, end)))
                    if isClass:
                        newClassSymbol(
                            ctx.owner,
                            name.asTypeName,
                            flags,
                            completer,
                            privateWithin,
                            coord,
                            compilationUnitInfo
                        )
                    else: newSymbol(ctx.owner, name, flags, completer, privateWithin, coord)

            registerSym(start, sym)
            annotOwner = if sym.owner.isClass: newLocalDummy(sym.owner) else: sym.owner
            sym.annotations := annotFns.map(_(annotOwner)).toList
            if sym.isOpaqueAlias: sym.setFlag(Deferred)
            isScala2MacroDefinedInScala3 = flags.`is`(Macro, butNot = Inline) and flags.`is`(Erased)
            match ctx.owner:
            case (cls: ClassSymbol) if not isScala2MacroDefinedInScala3 or cls == defn.StringContextClass:
                # Enter all members of classes that are not Scala 2 macros.
                #
                # For `StringContext`, enter `s`, `f` and `raw`
                # These definitions will be entered when defined in Scala 2. It is fine to enter them
                # as they are intrinsic macros and are specially handled by the compiler.
                # Dual macro definitions will not work on `StringContext` as we would enter the symbol twice.
                # But dual macros will never be needed for those definitions due to their intinsic nature.
                cls.enter(sym)
            case _: ()
            if (isClass):
                if sym.owner.`is`(Package):
                    if withCaptureChecks: sym.setFlag(CaptureChecked)
                    if isMagic: sym.setFlag(Magic)
                sym.completer.withDecls(newScope)
                forkAt(templateStart).indexTemplateParams()(using localContext(sym))
            else if (sym.isInlineMethod and not sym.`is`(Deferred)):
                sym.addAnnotation:
                    LazyBodyAnnotation: (ctx0: Context) ?=>
                        inContext(inlinedTreeContext(sym)(using ctx0))(forkAt(rhsStart).readTree())
            # avoids space leaks by not capturing the current context
            goto(start)
            sym

        private var lastPrivateWithin: Symbol := NoSymbol

        private def readModifiers(end: Addr, annotFns: ListBuffer[Symbol => Annotation] | Null)(using Context): FlagSet =
            """ Read modifier list flags, and optionally annotations.
               Sets `lastPrivateWithin` if such a modifier is read.
               (This is OK because since we need a Context, this method is single-threaded anyway;
                and it avoids a fair amount of allocations of ObjectRef/Tuple/some other multi-return mechanism)
            """
            lastPrivateWithin := NoSymbol
            var flags: FlagSet := EmptyFlags
            while (currentAddr.index != end.index):
                # inline so we don't need to allocate a ref for `flags`
                inline def addFlag(flag: FlagSet) =
                    flags |= flag
                    readByte()

                match nextByte:
                case PRIVATE: addFlag(Private)
                case PROTECTED: addFlag(Protected)
                case ABSTRACT:
                    readByte()
                    if currentAddr.index != end.index and nextByte == OVERRIDE: addFlag(AbsOverride)
                    else: flags |= Abstract
                case FINAL: addFlag(Final)
                case SEALED: addFlag(Sealed)
                case CASE: addFlag(Case)
                case IMPLICIT: addFlag(Implicit)
                case ERASED: addFlag(Erased)
                case LAZY: addFlag(Lazy)
                case OVERRIDE: addFlag(Override)
                case INLINE: addFlag(Inline)
                case INLINEPROXY: addFlag(InlineProxy)
                case MACRO: addFlag(Macro)
                case OPAQUE: addFlag(Opaque)
                case STATIC: addFlag(JavaStatic)
                case OBJECT: addFlag(Module)
                case TRAIT: addFlag(Trait)
                case ENUM: addFlag(Enum)
                case LOCAL: addFlag(Local)
                case SYNTHETIC: addFlag(Synthetic)
                case ARTIFACT: addFlag(Artifact)
                case MUTABLE: addFlag(Mutable)
                case FIELDaccessor: addFlag(Accessor)
                case CASEaccessor: addFlag(CaseAccessor)
                case COVARIANT: addFlag(Covariant)
                case CONTRAVARIANT: addFlag(Contravariant)
                case HASDEFAULT: addFlag(HasDefault)
                case STABLE: addFlag(StableRealizable)
                case EXTENSION: addFlag(Extension)
                case GIVEN: addFlag(Given)
                case PARAMsetter: addFlag(ParamAccessor)
                case PARAMalias: addFlag(SuperParamAlias)
                case EXPORTED: addFlag(Exported)
                case OPEN: addFlag(Open)
                case INVISIBLE: addFlag(Invisible)
                case TRANSPARENT: addFlag(Transparent)
                case INFIX: addFlag(Infix)
                case TRACKED: addFlag(Tracked)
                case INTO: addFlag(Into)
                case PRIVATEqualified:
                    readByte()
                    lastPrivateWithin := readWithin
                case PROTECTEDqualified:
                    addFlag(Protected)
                    lastPrivateWithin := readWithin
                case ANNOTATION:
                    annot = readAnnot
                    if annotFns != None: annotFns.addOne((sym: Symbol) => annot.complete(sym))
                case tag: assert(False, s"illegal modifier tag {tag} at {currentAddr}, end = {end}")
            flags

        private def readWithin(using Context): Symbol = readType().typeSymbol

        private def readAnnot(using Context): Trees.Lazy[Symbol => Annotation] =
            readByte()
            end = readEnd()
            readLater(end, reader =>
                tp = reader.readType()

                # Annotation trees may be inspected by macros via `annot.tree` and
                # spliced into a macro expansion; the re-typer of that expansion
                # requires every untyped tree to have a span (Typer.assertPositioned).
                # For incremental compilation the enclosing unpickling does not use
                # Mode.ReadPositions, so without this the deserialized annotation
                # tree has no spans and the re-typer crashes (issue #21383).
                def readAnnotTree(rdr: TreeReader)(using Context) =
                    if isCompactAnnotTypeTag(rdr.reader.nextByte): TypeTree(rdr.readType())
                    else: rdr.readTree()(using ctx.addMode(Mode.ReadPositions))

                lazyAnnotTree = reader.readLaterWithOwner(end, readAnnotTree(_))
                owner =>
                    new DeferredSymAndTree(tp.typeSymbol, lazyAnnotTree(owner).complete):
                        # Only force computation of symbol if it has the right name. This added
                        # amount of laziness is sometimes necessary to avoid cycles. Test case pos/i15980.
                        override def hasSymbol(sym: Symbol)(using Context) =
                            match tp:
                            case (tp: TypeRef):
                                match tp.designator:
                                case (name: Name): name == sym.name and tp.symbol == sym
                                case _: tp.symbol == sym
                            case _: self.symbol == sym
            )

        open def indexStats(end: Addr)(using Context): FlagSet =
            """ Create symbols for the definitions in the statement sequence between
                current address and `end`.
                @return  the largest subset of {NoInits, PureInterface} that a
                         trait owning the indexed statements can have as flags.
            """
            var initsFlags := NoInitsInterface
            while (currentAddr.index < end.index):
                match nextByte:
                case VALDEF | DEFDEF | TYPEDEF | TYPEPARAM | PARAM:
                    sym = symbolAtCurrent()
                    skipTree()
                    if (sym.isTerm and not sym.isOneOf(DeferredOrLazyOrMethod)): initsFlags := EmptyFlags
                    else if (sym.isClass or sym.isOneOf(Lazy | Method, butNot = Deferred) and not sym.isConstructor):
                        initsFlags &= NoInits
                    # i.e. initsFlags &~= PureInterface
                case IMPORT | EXPORT: skipTree()
                case PACKAGE: processPackage((pid, end) => indexStats(end))
                case _:
                    skipTree()
                    initsFlags := EmptyFlags
            assert(currentAddr.index == end.index)
            initsFlags

        open def processPackage[T](op: (RefTree, Addr) => Context ?=> T)(using Context): T =
            """ Process package with given operation `op`. The operation takes as arguments
                 - a `RefTree` representing the `pid` of the package,
                 - an end address,
                 - a context which has the processed package as owner
            """
            sctx = sourceChangeContext()
            if (sctx `ne` ctx): return processPackage(op)(using sctx)
            readByte()
            end = readEnd()
            pid = ref(readTreeRef()).asInstanceOf[RefTree]
            op(pid, end)(using localContext(pid.symbol.moduleClass))

        open def indexParams(tag: Int)(using Context): Unit =
            """ Create symbols the longest consecutive sequence of parameters with given
                `tag` starting at current address.
            """
            while (nextByte == tag):
                symbolAtCurrent()
                skipTree()

        open def indexTemplateParams()(using Context): Unit =
            """ Create symbols for all type and value parameters of template starting
                at current address.
            """
            assert(readByte() == TEMPLATE)
            readEnd()
            indexParams(TYPEPARAM)
            indexParams(PARAM)

        open def readIndexedDef()(using Context): Tree =
            """ If definition was already read by a completer, return the previously read tree
                or else read definition.
            """
            match treeAtAddr.remove(currentAddr):
            case Some(tree):
                assert(
                    tree != PoisonTree,
                    s"Cyclic reference while unpickling definition at address {currentAddr.index} in unit {ctx.compilationUnit}"
                )
                skipTree()
                tree
            case none:
                start = currentAddr
                treeAtAddr(start) := PoisonTree
                tree = readNewDef()
                treeAtAddr.remove(start)
                tree

        private def readNewDef()(using Context): Tree =
            sctx = sourceChangeContext()
            if (sctx `ne` ctx): return readNewDef()(using sctx)
            start = currentAddr
            sym = symAtAddr(start)
            tag = readByte()
            end = readEnd()

            def readParamss()(using Context): List[ParamClause] =
                def readRest() =
                    if nextByte == SPLITCLAUSE: readByte()
                    readParamss()

                match nextByte:
                case PARAM: readParams[ValDef](PARAM) :: readRest()
                case TYPEPARAM: readParams[TypeDef](TYPEPARAM) :: readRest()
                case EMPTYCLAUSE:
                    readByte()
                    Nil :: readRest()
                case _: Nil

            localCtx = localContext(sym)

            def readRhs(using Context): LazyTree =
                if (nothingButMods(end)): EmptyTree
                else if sym.isInlineMethod and not sym.`is`(Deferred):
                    # The body of an inline method is stored in an annotation, so no need to unpickle it again
                    new Trees.Lazy[Tree]:
                        def complete(using Context) = inlines.Inlines.bodyToInline(sym)
                else: readLater(end, _.readTree())

            def ValDef(tpt: Tree) =
                ta.assignType(untpd.ValDef(sym.name.asTermName, tpt, readRhs(using localCtx)), sym)

            def DefDef(paramss: List[ParamClause], paramsSyms: List[List[Symbol]], tpt: Tree) =
                sym.setParamss(paramsSyms)
                ta.assignType(untpd.DefDef(sym.name.asTermName, paramss, tpt, readRhs(using localCtx)), sym)

            def TypeDef(rhs: Tree) = ta.assignType(untpd.TypeDef(sym.name.asTypeName, rhs), sym)
            def ta = ctx.typeAssigner

            # If explicit nulls and `Yflexify-tasty` is enabled, and the source file did not have explicit
            # nulls enabled, nullify the member to allow for compatibility.
            def nullify(sym: Symbol) =
                if (ctx.flexifyTasty and not explicitNulls):
                    sym.info := ImplicitNullInterop.nullifyMember(sym, sym.info, sym.`is`(Enum))

            name = readName()
            pickling.println(s"reading def of {name} at {start}")

            val tree: MemberDef =
                match tag:
                case DEFDEF:
                    paramDefss = readParamss()(using localCtx)
                    tpt = readTpt()(using localCtx)
                    paramss = paramDefss.nestedMap(_.symbol)
                    normalizedParamss = normalizeIfConstructor(paramss, name == nme.CONSTRUCTOR)

                    resType =
                        if name == nme.CONSTRUCTOR: effectiveResultType(sym, normalizedParamss)
                        else if sym.isAllOf(Given | Method) and Feature.enabled(Feature.modularity):
                            addParamRefinements(tpt.tpe, normalizedParamss)
                        else: tpt.tpe

                    sym.info := methodType(normalizedParamss, resType)
                    nullify(sym)
                    DefDef(paramDefss, paramss, tpt)
                case VALDEF:
                    tpt = readTpt()(using localCtx)
                    sym.info := tpt.tpe.suppressIntoIfParam(sym)
                    nullify(sym)
                    ValDef(tpt)
                case TYPEDEF | TYPEPARAM:
                    if (sym.isClass):
                        sym.owner.ensureCompleted()  # scalacLinkedClass uses unforcedDecls. Make sure it does not miss anything.
                        companion = sym.scalacLinkedClass
                        # Is the companion defined in the same Tasty file as `sym`?
                        # The only case to check here is if `sym` is a root. In this case
                        # `companion` might have been entered by the environment but it might
                        # be missing from the Tasty file. So we check explicitly for that.
                        def isCodefined = roots.contains(companion.denot) == seenRoots.contains(companion)
                        if (companion.exists and isCodefined): sym.registerCompanion(companion)
                        TypeDef(readTemplate(using localCtx))
                    else:
                        sym.info := TypeBounds.empty  # needed to avoid cyclic references when unpickling rhs, see i3816.scala
                        sym.setFlag(Provisional)
                        rhs = readTpt()(using localCtx)
                        sym.info :=
                            new NoCompleter:
                                override def complete(denot: SymDenotation)(using Context): Unit =
                                    if not isBestEffortTasty: unsupported("complete")

                                override def completerTypeParams(sym: Symbol)(using Context) = rhs.tpe.typeParams

                        def opaqueToBounds(info: Type): Type =
                            tparamSyms =
                                match rhs:
                                case LambdaTypeTree(tparams, body): tparams.map(_.symbol.asType)
                                case _: Nil

                            sym.opaqueToBounds(info, rhs, tparamSyms)

                        info = checkNonCyclic(sym, rhs.tpe.toBounds, reportErrors = False)
                        if sym.isOpaqueAlias:
                            sym.info := opaqueToBounds(info)
                            sym.typeRef.recomputeDenot()  # make sure we see the new bounds from now on
                        else:
                            sym.info := info
                            if (tag == TYPEPARAM): nullify(sym)
                        sym.resetFlag(Provisional)
                        TypeDef(rhs)
                case PARAM:
                    tpt = readTpt()(using localCtx)
                    assert(nothingButMods(end))
                    sym.info := tpt.tpe.suppressIntoIfParam(sym)
                    nullify(sym)
                    ValDef(tpt)

            goto(end)
            setSpan(start, tree)
            # Dealias any non-accessible type alias in the type of `sym`. This can be
            # skipped for types (see `checkNoPrivateLeaks` for why) as well as for
            # param accessors since they can't refer to an inaccesible type member of
            # the class.
            if not sym.isType and not sym.`is`(ParamAccessor): sym.info := ta.avoidPrivateLeaks(sym)
            if (ctx.settings.XreadComments.value):
                assert(ctx.docCtx.isDefined, "`-Xread-docs` enabled, but no `docCtx` is set.")
                commentUnpicklerOpt.foreach: commentUnpickler =>
                    comment = commentUnpickler.commentAt(start)
                    ctx.docCtx.get.addDocstring(tree.symbol, comment)
                    tree.setComment(comment)
            sym1 = tree.ensureHasSym(sym)
            tree.setDefTree(sym1)

        private def readParentType()(using Context): Type =
            """ Read enough of parent to determine its type, without reading arguments
                of applications. This is necessary to make TreeUnpickler as lazy as Namer
                in this regard. See i16673 for a test case.
            """
            match readByte():
            case TYPEAPPLY:
                end = readEnd()
                tycon = readParentType()
                if tycon.typeParams.isEmpty:
                    goto(end)
                    tycon
                else:
                    args = until(end)(readTpt())
                    cls = tycon.classSymbol
                    assert(cls.typeParams.hasSameLengthAs(args))
                    cls.typeRef.appliedTo(args.tpes)
            case APPLY | BLOCK:
                end = readEnd()
                try: readParentType()
                finally: goto(end)
            case SELECTin:
                end = readEnd()
                readName()
                match readTree():
                case (nu: New):
                    try: nu.tpe
                    finally: goto(end)
                case other if isBestEffortTasty:
                    try: other.tpe
                    finally: goto(end)
            case SHAREDterm: forkAt(readAddr()).readParentType()
            case SELECT if isBestEffortTasty:
                goto(readEnd())
                new PreviousErrorType

        open def readParents(withArgs: Boolean)(using Context): List[Tree] =
            """ Read template parents
                @param  withArgs if false, only read enough of parent trees to determine their type
                                 but skip constructor arguments. Return any trees that were partially
                                 parsed in this way as InferredTypeTrees.
            """
            collectWhile:
                tag = nextByte
                tag != SELFDEF and tag != DEFDEF and tag != SPLITCLAUSE
            .apply:
                match nextUnsharedTag:
                case APPLY | TYPEAPPLY | BLOCK:
                    if withArgs: readTree() else: InferredTypeTree().withType(readParentType())
                case _: readTpt()

        private def templateStatsContext(cls: ClassSymbol)(using Context): Context =
            """ The context in which the template stats of `cls` are read."""
            if cls.isInlineTrait:
                # The stats of an inline trait are read eagerly (see `strictOrLazyStats`) and inlined into the
                # classes extending it, so they need the same context as inline method bodies. The reader captures
                # mode and source when it is created, so they must be set here.
                inlinedTreeContext(cls)
            else: ctx

        private def readTemplate(using Context): Template =
            start = currentAddr
            assert(sourcePathAt(start).isEmpty)
            cls = ctx.owner.asClass

            assumedSelfType =
                if (cls.`is`(Module) and cls.owner.isClass): TermRef(cls.owner.thisType, cls.name.sourceModuleName)
                else: NoType

            cls.info := new TempClassInfo(cls.owner.thisType, cls, cls.unforcedDecls, assumedSelfType)
            localDummy = symbolAtCurrent()
            parentCtx = ctx.withOwner(localDummy)
            assert(readByte() == TEMPLATE)
            end = readEnd()
            tparams = readIndexedParams[TypeDef](TYPEPARAM)
            vparams = readIndexedParams[ValDef](PARAM)

            # It's important to index the class definitions before unpickling the parents
            # (see the parents-cycle test for examples where this matter)
            bodyFlags =
                bodyIndexer = fork
                # The first DEFDEF corresponds to the primary constructor
                while:
                    tag = bodyIndexer.reader.nextByte
                    tag != DEFDEF and tag != SPLITCLAUSE
                : bodyIndexer.skipParentTree()
                bodyIndexer.indexStats(end)

            parentReader = fork
            parents = readParents(withArgs = False)(using parentCtx)
            parentTypes = parents.map(_.tpe.dealiasKeepAnnots.separateRefinements(cls, None))
            if cls.`is`(JavaDefined) and parentTypes.exists(_.derivesFrom(defn.JavaAnnotationClass)):
                cls.setFlag(JavaAnnotation)

            _self_ =
                if (nextByte == SELFDEF):
                    readByte()
                    untpd.ValDef(readName(), readTpt(), EmptyTree).withType(NoType)
                else: EmptyValDef

            cls.setNoInitsFlags(parentsKind(parents), bodyFlags)
            cls.info :=
                ClassInfo(cls.owner.thisType, cls, parentTypes, cls.unforcedDecls, selfInfo = if (_self_.isEmpty): NoType else: _self_.tpt.tpe).integrateOpaqueMembers

            constr =
                if nextByte == SPLITCLAUSE:
                    assert(unpicklingJava, s"unexpected SPLITCLAUSE at {start}")
                    tag = readByte()
                    def ta = ctx.typeAssigner
                    flags = Flags.JavaDefined | Flags.PrivateLocal | Flags.Invisible

                    ctorCompleter =
                        new LazyType:
                            def complete(denot: SymDenotation)(using Context) =
                                sym = denot.symbol
                                pflags = flags | Flags.Param
                                tparamRefs = tparams.map(_.symbol.asType)

                                lazy val derivedTparamSyms: List[TypeSymbol] =
                                    tparams.map: tdef =>
                                        completer =
                                            new LazyType:
                                                def complete(denot: SymDenotation)(using Context) =
                                                    denot.info := tdef.symbol.asType.info.subst(tparamRefs, derivedTparamRefs)

                                        newSymbol(sym, tdef.name, Flags.JavaDefined | Flags.Param, completer, coord = cls.coord)

                                lazy val derivedTparamRefs: List[Type] = derivedTparamSyms.map(_.typeRef)
                                vparamSym = newSymbol(sym, nme.syntheticParamName(1), pflags, defn.UnitType, coord = cls.coord)
                                val vparamSymss: List[List[Symbol]] = List(vparamSym) :: Nil
                                paramSymss = if derivedTparamSyms.nonEmpty: derivedTparamSyms :: vparamSymss else: vparamSymss
                                res = effectiveResultType(sym, paramSymss)
                                denot.info := methodType(paramSymss, res)
                                denot.setParamss(paramSymss)

                    ctorSym = newSymbol(ctx.owner, nme.CONSTRUCTOR, flags, ctorCompleter, coord = coordAt(start))
                    tpd.DefDef(ctorSym, EmptyTree).setDefTree  # fake primary constructor
                else: readIndexedDef().asInstanceOf[DefDef]

            val mappedParents: LazyTreeList =
                if parents.exists(_.isInstanceOf[InferredTypeTree]):
                    # parents were not read fully, will need to be read again later on demand
                    new LazyReader(
                        parentReader,
                        localDummy,
                        ctx.mode,
                        ctx.source,
                        _.readParents(withArgs = True).map(_.changeOwner(localDummy, constr.symbol))
                    )
                else: parents

            lazyStats =
                readLater(end, rdr =>
                    stats = rdr.readIndexedStats(localDummy, end)
                    tparams ++ vparams ++ stats
                )(using templateStatsContext(cls))

            NamerOps.addConstructorProxies(cls)
            NamerOps.addContextBoundCompanions(cls)

            # Because opaque types can appear in inline traits and these are only allowed to be completed once (otherwise cyclic reference error)
            # we need to force the body stats now if we have an inline trait so that we don't complete them twice, once in the LazyBodyAnnot and once
            # in the main code.
            strictOrLazyStats =
                if cls.isInlineTrait:
                    strictStats = lazyStats.complete
                    cls.addAnnotation:
                        LazyBodyAnnotation: (ctx0: Context) ?=>
                            inContext(inlinedTreeContext(cls)(using ctx0)):
                                # avoids space leaks by not capturing the current context
                                inlinedMembers =
                                    strictStats.filter(member => inlines.Inlines.isInlineableFromInlineTrait(cls, member))

                                Block(inlinedMembers, unitLiteral).withSpan(cls.span)
                    strictStats
                else: lazyStats

            setSpan(
                start,
                untpd.Template(constr, mappedParents, _self_, strictOrLazyStats).withType(localDummy.termRef)
            )

        open def skipToplevel()(using Context): Unit =
            if (not isAtEnd and isTopLevel):
                skipTree()
                skipToplevel()

        open def isTopLevel(using Context): Boolean = nextByte == IMPORT or nextByte == PACKAGE

        open def readTopLevel()(using Context): List[Tree] =
            @tailrec def read(acc: ListBuffer[Tree]): List[Tree] =
                if (isTopLevel):
                    acc += readIndexedStat(NoSymbol)
                    if (not isAtEnd): read(acc) else: acc.toList
                else: #[ top-level trees which are not imports or packages are not part of tree ]# acc.toList

            read(new ListBuffer[tpd.Tree])

        open def readIndexedStat(exprOwner: Symbol)(using Context): Tree =
            match nextByte:
            case TYPEDEF | VALDEF | DEFDEF: readIndexedDef()
            case IMPORT: readImportOrExport(Import(_, _))()
            case EXPORT: readImportOrExport(Export(_, _))()
            case PACKAGE:
                start = currentAddr
                processPackage((pid, end) => setSpan(start, PackageDef(pid, readIndexedStats(exprOwner, end))))
            case _: readTree()(using ctx.withOwner(exprOwner))

        inline def readImportOrExport(inline mkTree: (Tree, List[untpd.ImportSelector]) => Tree)()(using Context): Tree =
            start = currentAddr
            readByte()
            readEnd()
            expr = readTree()
            setSpan(start, mkTree(expr, readSelectors()))

        open def readSelectors()(using Context): List[untpd.ImportSelector] =
            if nextByte == IMPORTED:
                start = currentAddr
                assert(sourcePathAt(start).isEmpty)
                readByte()
                name = readName()
                val `from` = setSpan(start, untpd.Ident(name))

                selector =
                    match nextByte:
                    case RENAMED:
                        start2 = currentAddr
                        readByte()
                        to = setSpan(start2, untpd.Ident(readName()))
                        untpd.ImportSelector(`from`, to, EmptyTree)
                    case BOUNDED:
                        start2 = currentAddr
                        readByte()
                        bound = setSpan(start2, untpd.TypedSplice(readTpt()))
                        untpd.ImportSelector(`from`, EmptyTree, bound)
                    case _: untpd.ImportSelector(`from`)

                selector :: readSelectors()
            else: Nil

        open def readIndexedStats[T](exprOwner: Symbol, end: Addr, k: (List[Tree], Context) => T = sameTrees)(using Context): T =
            buf = new mutable.ListBuffer[Tree]
            var curCtx := ctx
            while currentAddr.index < end.index:
                stat = readIndexedStat(exprOwner)(using curCtx)
                buf += stat
                match stat:
                case (stat: Import): curCtx := curCtx.importContext(stat, stat.symbol)
                case _: ()
            assert(currentAddr.index == end.index)
            k(buf.toList, curCtx)

        open def readStats[T](exprOwner: Symbol, end: Addr, k: (List[Tree], Context) => T = sameTrees)(using Context): T =
            fork.indexStats(end)
            readIndexedStats(exprOwner, end, k)

        private def sameTrees(xs: List[Tree], ctx: Context) = xs

        open def readIndexedParams[T <: MemberDef](tag: Int)(using Context): List[T] =
            collectWhile(nextByte == tag)(readIndexedDef().asInstanceOf[T])

        open def readParams[T <: MemberDef](tag: Int)(using Context): List[T] =
            if nextByte == tag:
                fork.indexParams(tag)
                readIndexedParams(tag)
            else: Nil

        open def readMagicRefinements(owner: Symbol, end: Addr)(using Context): List[Tree] =
            buf = new mutable.ListBuffer[Tree]
            while currentAddr.index < end.index:
                createMemberSymbol()
                buf += readNewDef()
            buf.toList

        # ------ Reading trees -----------------------------------------------------

        private def ElidedTree(tpe: Type)(using Context): Tree = untpd.Ident(nme.WILDCARD).withType(tpe)

        open def readTree()(using Context): Tree =
            sctx = sourceChangeContext()
            if (sctx `ne` ctx): return readTree()(using sctx)
            start = currentAddr
            tag = readByte()
            pickling.println(s"reading term {astTagToString(tag)} at {start}, {ctx.source}")

            def readPathTree(): Tree =
                goto(start)
                match readType():
                case (path: TypeRef): TypeTree(path)
                case (path: TermRef): ref(path)
                case AndType(_: TermRef, _: TypeRef) as path: TypeTree(path)
                case AndType(_: TypeRef, _: TermRef) as path: TypeTree(path)
                case (path: ThisType): untpd.This(untpd.EmptyTypeIdent).withType(path)
                case (path: ConstantType): Literal(path.value)
                case (path: ErrorType) if isBestEffortTasty: TypeTree(path)

            def makeSelect(qual: Tree, name: Name, denot: Denotation): Select =
                var qualType := qual.tpe.widenIfUnstable
                owner = denot.symbol.maybeOwner

                tpe0 =
                    match name:
                    case (name: TypeName): TypeRef(qualType, name, denot)
                    case (name: TermName): TermRef(qualType, name, denot)

                tpe = tpe0.makePackageObjPrefixExplicit
                ConstFold.Select(untpd.Select(qual, name).withType(tpe))

            def completeSelect(name: Name, sig: Signature, target: Name): Select =
                qual = readTree()

                denot =
                    if unpicklingJava and name == tpnme.Object and qual.symbol == defn.JavaLangPackageVal:
                        defn.FromJavaObjectSymbol.denot
                    else:
                        qualType = qual.tpe.widenIfUnstable
                        if name == nme.CONSTRUCTOR and qualType.classSymbol.`is`(JavaAnnotation):
                            # #19951 Disregard the signature (or the absence thereof) for constructors of Java annotations
                            # Note that Java annotations always have a single public constructor
                            # They may have a PrivateLocal constructor if compiled from source in mixed compilation
                            qualType.findMember(name, qualType, excluded = Private)
                        else: accessibleDenot(qualType, name, sig, target)

                makeSelect(qual, name, denot)

            def readQualId(): (untpd.Ident, TypeRef) =
                qual = readTree().asInstanceOf[untpd.Ident]
                (untpd.Ident(qual.name).withSpan(qual.span), qual.tpe.asInstanceOf[TypeRef])

            def accessibleDenot(qualType: Type, name: Name, sig: Signature, target: Name) =
                pre = ctx.typeAssigner.maybeSkolemizePrefix(qualType, name)
                d = qualType.findMember(name, pre).atSignature(sig, target)
                if (not d.symbol.exists or d.symbol.isAccessibleFrom(pre)): d
                else: qualType.findMember(name, pre, excluded = Private).atSignature(sig, target)

            def readSimpleTree(): Tree =
                match tag:
                case SHAREDterm: forkAt(readAddr()).readTree()
                case IDENT: untpd.Ident(readName()).withType(readType())
                case ELIDED:
                    if not isOutline:
                        msg =
                            s"Illegal elided tree in unpickler at {start} without {attributeTagToString(OUTLINEattr)}, {ctx.source}"

                        report.error(msg)
                    ElidedTree(readType())
                case IDENTtpt: untpd.Ident(readName().toTypeName).withType(readType())
                case SELECT:
                    match readName():
                    case SignedName(name, sig, target): completeSelect(name, sig, target)
                    case name: completeSelect(name, Signature.NotAMethod, EmptyTermName)
                case SELECTtpt:
                    name = readName().toTypeName
                    completeSelect(name, Signature.NotAMethod, EmptyTermName)
                case QUALTHIS:
                    val (qual, tref) = readQualId()
                    untpd.This(qual).withType(ThisType.raw(tref))
                case NEW: New(readTpt())
                case THROW: Throw(readTree())
                case SINGLETONtpt: SingletonTypeTree(readTree())
                case BYNAMEtpt: ByNameTypeTree(readTpt())
                case NAMEDARG: NamedArg(readName(), readTree())
                case EXPLICITtpt: readTpt()
                case _: readPathTree()

            def constructorApply(fn: Tree, args: List[Tree]): Tree =
                """ Adapt constructor calls for Java annot constructors and for the new scheme of `using` clauses.

                    #19951 If the `fn` is the constructor of a Java annotation, reorder and refill
                    arguments against the constructor signature. Only reorder if all the arguments
                    are `NamedArg`s, which is always the case if the TASTy was produced by 3.5+.
                    If some arguments are positional, only *add* missing arguments to the right
                    and hope for the best; this will at least fix #19951 after the fact if the new
                    annotation fields are added after all the existing ones.

                    Otherwise, adapt calls where class has only using clauses from old to new scheme.
                    or class has mixed using clauses and other clauses.
                    Old: leading (), new: nothing, or trailing () if all clauses are using clauses.
                    This is necessary so that we can read pre-3.2 Tasty correctly. There,
                    constructor calls use the old scheme, but constructor definitions already
                    use the new scheme, since they are reconstituted with normalizeIfConstructor.
                """
                if fn.symbol.owner.`is`(JavaAnnotation):
                    tpd.Apply(fn, fixArgsToJavaAnnotConstructor(fn.tpe.widen, args))
                else if fn.tpe.widen.isContextualMethod and args.isEmpty:
                    fn.withAttachment(SuppressedApplyToNone, ())
                else:
                    fn1 =
                        match fn:
                        case Apply(fn1, Nil) if fn.removeAttachment(InsertedApplyToNone).isDefined:
                            # We thought we inserted a final `()` but hit a user-written `()` instead.
                            # Remove the inserted `()`.
                            fn1
                        case _: fn

                    res = tpd.Apply(fn1, args)
                    if fn.removeAttachment(SuppressedApplyToNone).isEmpty: res
                    else:
                        match res.tpe.widen:
                        case MethodType(params) as mt:
                            if params.isEmpty:
                                # Assume it's the final synthesized `()` parameter
                                res.appliedToNone.withAttachment(InsertedApplyToNone, ())
                            else if mt.isContextualMethod: res.withAttachment(SuppressedApplyToNone, ())
                            else: res

            def fixArgsToJavaAnnotConstructor(methType: Type, args: List[Tree]): List[Tree] =
                match methType:
                case (methType: MethodType):
                    formalNames = methType.paramNames
                    sizeCmp = args.sizeCompare(formalNames)
                    def makeDefault(name: TermName, tpe: Type): NamedArg = NamedArg(name, Underscore(tpe))

                    def extendOnly(args: List[NamedArg]): List[NamedArg] =
                        if sizeCmp < 0:
                            argsSize = args.size

                            val additionalArgs: List[NamedArg] =
                                formalNames.drop(argsSize).lazyZip(methType.paramInfos.drop(argsSize)).map(makeDefault(_, _))

                            args ::: additionalArgs
                        else: args
                    # fast path

                    if formalNames.isEmpty:
                        # fast path
                        args
                    else if sizeCmp > 0:
                        # Something's wrong anyway; don't touch anything
                        args
                    else if args.exists(not _.isInstanceOf[NamedArg]):
                        # Pre 3.5 TASTy -- do our best, assuming that args match as a prefix of the formals
                        prefixMatch =
                            args.lazyZip(formalNames).forall:
                                case (NamedArg(actualName, _), formalName): actualName == formalName
                                case _: True

                        # If the prefix does not match, something's wrong; don't touch anything
                        if not prefixMatch: args
                        else:
                            # Turn non-named args to named and extend with defaults
                            extendOnly:
                                args.lazyZip(formalNames).map:
                                    case (arg: NamedArg, _): arg
                                    case (arg, formalName): NamedArg(formalName, arg)
                    else:
                        # Good TASTy where all the arguments are named; reorder and extend if needed
                        namedArgs = args.asInstanceOf[List[NamedArg]]
                        prefixMatch = namedArgs.lazyZip(formalNames).forall((arg, formalName) => arg.name == formalName)
                        if prefixMatch:
                            # fast path, extend only
                            extendOnly(namedArgs)
                        else:
                            # needs reordering, and possibly fill in holes for default arguments
                            argsByName = mutable.Map.`from`(namedArgs.map(arg => (arg.name, arg)))

                            reconstructedArgs =
                                formalNames.lazyZip(methType.paramInfos).map: (name, tpe) =>
                                    argsByName.remove(name).getOrElse(makeDefault(name, tpe))

                            if argsByName.nonEmpty:
                                # something's wrong; don't touch anything
                                args
                            else: reconstructedArgs
                case _: args
            end fixArgsToJavaAnnotConstructor

            def quotedExpr(fn: Tree, args: List[Tree]): Tree =
                val TypeApply(_, targs) = (fn: @unchecked)
                untpd.Quote(args.head, Nil).withBodyType(targs.head.tpe)

            def splicedExpr(fn: Tree, args: List[Tree]): Tree =
                val TypeApply(_, targs) = (fn: @unchecked)
                Splice(args.head, targs.head.tpe)

            def nestedSpliceExpr(fn: Tree, args: List[Tree]): Tree =
                match fn:
                case Apply(TypeApply(_, targs), _ :: Nil): #[ nestedSplice[T](quotes)(expr) ]# Splice(args.head, targs.head.tpe)
                case _: #[ nestedSplice[T](quotes) ]# tpd.Apply(fn, args)

            def simplifyLub(tree: Tree): Tree =
                tree.overwriteType(tree.tpe.simplified)
                tree

            def readLengthTree(): Tree =
                end = readEnd()

                result =
                    match (tag: @switch):
                    case SUPER:
                        qual = readTree()
                        val (mixId, mixTpe) = ifBefore(end)(readQualId(), (untpd.EmptyTypeIdent, NoType))
                        tpd.Super(qual, mixId, mixTpe.typeSymbol)
                    case APPLY:
                        fn = readTree()
                        sym = fn.symbol
                        args = until(end)(readTree())
                        if sym.isConstructor: constructorApply(fn, args)  # decode pre 3.5.0 encoding  # decode pre 3.5.0 encoding  # decode pre 3.5.0 encoding
                        else if sym == defn.QuotedRuntime_exprQuote: quotedExpr(fn, args)
                        else if sym == defn.QuotedRuntime_exprSplice: splicedExpr(fn, args)
                        else if sym == defn.QuotedRuntime_exprNestedSplice: nestedSpliceExpr(fn, args)
                        else if isSpuriousApply(fn, args): fn
                        else: tpd.Apply(fn, args)
                    case TYPEAPPLY: tpd.TypeApply(readTree(), until(end)(readTpt()))
                    case APPLYsigpoly:
                        fn = readTree()
                        methType = readType()
                        args = until(end)(readTree())
                        fun2 = typer.Applications.retypeSignaturePolymorphicFn(fn, methType)
                        tpd.Apply(fun2, args)
                    case TYPED:
                        expr = readTree()
                        tpt = readTpt()
                        Typed(expr, tpt)
                    case ASSIGN: Assign(readTree(), readTree())
                    case BLOCK:
                        exprReader = fork
                        skipTree()
                        readStats(ctx.owner, end, (stats, ctx) => Block(stats, exprReader.readTree()(using ctx)))
                    case INLINED:
                        exprReader = fork
                        skipTree()

                        def maybeCall =
                            match nextUnsharedTag:
                            case VALDEF | DEFDEF: EmptyTree
                            case _: readTree()

                        call = ifBefore(end)(maybeCall, EmptyTree)
                        bindings = readStats(ctx.owner, end).asInstanceOf[List[ValOrDefDef]]
                        expansion = exprReader.readTree()  # need bindings in scope, so needs to be read before
                        Inlined(call, bindings, expansion)
                    case IF:
                        if (nextByte == INLINE):
                            readByte()
                            InlineIf(readTree(), readTree(), readTree())
                        else: If(readTree(), readTree(), readTree())
                    case LAMBDA:
                        meth = readTree()
                        tpt = ifBefore(end)(readTpt(), EmptyTree)
                        Closure(Nil, meth, tpt)
                    case MATCH:
                        simplifyLub:
                            if (nextByte == IMPLICIT):
                                readByte()
                                InlineMatch(EmptyTree, readCases(end))
                            else if (nextByte == INLINE):
                                readByte()
                                InlineMatch(readTree(), readCases(end))
                            else if nextByte == SUBMATCH:
                                readByte()
                                SubMatch(readTree(), readCases(end))
                            else: Match(readTree(), readCases(end))
                    case RETURN:
                        val `from` = readSymRef()
                        expr = ifBefore(end)(readTree(), EmptyTree)
                        Return(expr, Ident(`from`.termRef))
                    case WHILE: WhileDo(readTree(), readTree())
                    case TRY: simplifyLub(Try(readTree(), readCases(end), ifBefore(end)(readTree(), EmptyTree)))
                    case SELECTouter:
                        levels = readNat()
                        readTree().outerSelect(levels, SkolemType(readType()))
                    case SELECTin:
                        var sname := readName()
                        qual = readTree()
                        ownerTpe = readType()
                        owner = ownerTpe.typeSymbol
                        val SignedName(name, sig, target) = (sname: @unchecked)  # only methods with params use SELECTin
                        qualType = qual.tpe.widenIfUnstable
                        prefix = ctx.typeAssigner.maybeSkolemizePrefix(qualType, name)

                        def lookupInSuper(using Context) =
                            """ Tasty should still be able to resolve a method from another root class,
                                even if it has been moved to a super type,
                                or an override has been removed.

                                This is tested in
                                - sbt-test/tasty-compat/remove-override
                                - sbt-test/tasty-compat/move-method
                            """
                            cls = ownerTpe.classSymbol
                            if cls.exists:
                                cls.asClass.classDenot.findMember(name, cls.thisType, EmptyFlags, excluded = Private).atSignature(
                                    sig,
                                    target
                                )
                            else: NoDenotation

                        def searchDenot(using Context): Denotation =
                            if owner.`is`(JavaAnnotation) and name == nme.CONSTRUCTOR:
                                # #19951 Fix up to read TASTy produced before 3.5.0 -- ignore the signature
                                ownerTpe.nonPrivateDecl(name).asSeenFrom(prefix)
                            else:
                                d = ownerTpe.decl(name).atSignature(sig, target)
                                (if not d.exists: lookupInSuper else: d).asSeenFrom(prefix)

                        denot = inContext(ctx.addMode(Mode.ResolveFromTASTy))(searchDenot)  # able to resolve Invisible members
                        makeSelect(qual, name, denot)
                    case REPEATED:
                        elemtpt = readTpt()
                        SeqLiteral(until(end)(readTree()), elemtpt)
                    case BIND:
                        sym = symAtAddr.getOrElse(start, forkAt(start).createSymbol())
                        readName()
                        readType()
                        body = readTree()
                        givenFlags = readModifiers(end, None)
                        sym.setFlag(givenFlags)
                        Bind(sym, body)
                    case ALTERNATIVE: Alternative(until(end)(readTree()))
                    case UNAPPLY:
                        fn = readTree()

                        implicitArgs =
                            collectWhile(nextByte == IMPLICITarg):
                                readByte()
                                readTree()

                        patType = readType()
                        argPats = until(end)(readTree())
                        unapply = UnApply(fn, implicitArgs, argPats, patType)
                        if fn.symbol == defn.QuoteMatching_ExprMatch_unapply or fn.symbol == defn.QuoteMatching_TypeMatch_unapply:  # decode pre 3.5.0 encoding
                            QuotePatterns.decode(unapply)
                        else: unapply
                    case REFINEDtpt:
                        refineCls = symAtAddr.getOrElse(start, newRefinedClassSymbol(coordAt(start))).asClass
                        registerSym(start, refineCls)
                        typeAtAddr(start) := refineCls.typeRef
                        if isMagic and nextByte == TYPED:
                            readByte()
                            val (id: Ident) = readTree().runtimeChecked
                            refineCls.enter(newSelfSym(refineCls, id.name.asTermName))
                        parent = readTpt()

                        refinements =
                            if isMagic: readMagicRefinements(refineCls, end)(using localContext(refineCls))
                            else: readStats(refineCls, end)(using localContext(refineCls))

                        RefinedTypeTree(parent, refinements, refineCls)
                    case APPLIEDtpt:
                        # If we do directly a tpd.AppliedType tree we might get a
                        # wrong number of arguments in some scenarios reading F-bounded
                        # types. This came up in #137 of collection strawman.
                        tycon = readTpt()
                        args = until(end)(readTpt())
                        tree = untpd.AppliedTypeTree(tycon, args)
                        ownType = ctx.typeAssigner.processAppliedType(tycon.tpe.safeAppliedTo(args.tpes))
                        tree.withType(ownType)
                    case ANNOTATEDtpt: Annotated(readTpt(), readTree())
                    case LAMBDAtpt:
                        tparams = readParams[TypeDef](TYPEPARAM)
                        body = readTpt()
                        LambdaTypeTree(tparams, body)
                    case MATCHtpt:
                        fst = readTpt()
                        val (bound, scrut) = if (nextUnsharedTag == CASEDEF): (EmptyTree, fst) else: (fst, readTpt())
                        tpt = MatchTypeTree(bound, scrut, readCases(end))
                        # If a match type definition can reduce (e.g. Id in i18261.min)
                        # then it's important to trigger that reduction
                        # before a TypeVar is added to the constraint,
                        # associated to the match type's type parameter.
                        # Otherwise, if the reduction is triggered with that constraint,
                        # the reduction will be simplified,
                        # at which point the TypeVar will replace the type parameter
                        # and then that TypeVar will be cached
                        # as the reduction of the match type definition!
                        #
                        # We also override the type, as that's what Typer does.
                        tpt.overwriteType(tpt.tpe.normalized)
                        tpt
                    case TYPEBOUNDStpt:
                        lo = readTpt()
                        hi = if currentAddr == end: lo else: readTpt()
                        alias = if currentAddr == end: EmptyTree else: readTpt()
                        createNullableTypeBoundsTree(lo, hi, alias)
                    case QUOTE: Quote(readTree(), Nil).withBodyType(readType())
                    case SPLICE: Splice(readTree()).withType(readType())
                    case QUOTEPATTERN:
                        bodyReader = fork
                        skipTree()
                        quotes = readTree()
                        patType = readType()
                        bindings = readStats(ctx.owner, end)
                        body = bodyReader.readTree()  # need bindings in scope, so needs to be read before
                        QuotePattern(bindings, body, quotes, patType)
                    case SPLICEPATTERN:
                        pat = readTree()
                        patType = readType()
                        val (targs, args) = until(end)(readTree()).span(_.isType)
                        SplicePattern(pat, targs, args, patType)
                    case HOLE: readHole(end, isTerm = True)
                    case _: readPathTree()

                assert(currentAddr == end, s"{start} {currentAddr} {end} {astTagToString(tag)}")
                result

            tree = if (tag < firstLengthTreeTag): readSimpleTree() else: readLengthTree()
            setSpan(start, tree)

        open def readTpt()(using Context): Tree =
            sctx = sourceChangeContext()
            if (sctx `ne` ctx): return readTpt()(using sctx)
            start = currentAddr

            tree =
                match nextByte:
                case SHAREDterm:
                    readByte()
                    forkAt(readAddr()).readTpt()
                case BLOCK:
                    readByte()
                    end = readEnd()
                    typeReader = fork
                    skipTree()
                    aliases = readStats(ctx.owner, end)
                    tpt = typeReader.readTpt()
                    Block(aliases, tpt)
                case HOLE:
                    readByte()
                    end = readEnd()
                    readHole(end, isTerm = False)
                case _:
                    if (isTypeTreeTag(nextByte)): readTree()
                    else:
                        start = currentAddr
                        tp = readType()
                        if (tp.exists): setSpan(start, TypeTree(tp)) else: EmptyTree

            setSpan(start, tree)

        open def readCases(end: Addr)(using Context): List[CaseDef] =
            collectWhile((nextUnsharedTag == CASEDEF) and currentAddr != end):
                if (nextByte == SHAREDterm):
                    readByte()
                    forkAt(readAddr()).readCase()(using ctx.fresh.setNewScope)
                else: readCase()(using ctx.fresh.setNewScope)

        open def readCase()(using Context): CaseDef =
            sctx = sourceChangeContext()
            if (sctx `ne` ctx): return readCase()(using sctx)
            start = currentAddr
            assert(readByte() == CASEDEF)
            end = readEnd()
            pat = readTree()
            rhs = readTree()
            guard = ifBefore(end)(readTree(), EmptyTree)
            setSpan(start, CaseDef(pat, guard, rhs))

        open def readHole(end: Addr, isTerm: Boolean)(using Context): Tree =
            idx = readNat()
            tpe = readType()
            args = until(end)(readTree())
            Hole(isTerm, idx, args, EmptyTree, tpe)

        open def readLater[T <: AnyRef](end: Addr, op: TreeReader => Context ?=> T)(using Context): Trees.Lazy[T] =
            readLaterWithOwner(end, op)(ctx.owner)

        open def readLaterWithOwner[T <: AnyRef](end: Addr, op: TreeReader => Context ?=> T)(using Context): Symbol => Trees.Lazy[T] =
            localReader = fork
            goto(end)
            mode = ctx.mode
            source = ctx.source
            owner => new LazyReader(localReader, owner, mode, source, op)

        # ------ Setting positions ------------------------------------------------

        open def spanAt(addr: Addr)(using Context): Span =
            """ Pickled span for `addr`."""
            if (ctx.mode.`is`(Mode.ReadPositions)):
                match posUnpicklerOpt:
                case Some(posUnpickler): posUnpickler.spanAt(addr)
                case _: NoSpan
            else: NoSpan

        open def coordAt(addr: Addr)(using Context): Coord =
            """ Coordinate for the symbol at `addr`."""
            span = spanAt(addr)
            if (span.exists): spanCoord(span) else: indexCoord(addr.index)

        open def sourcePathAt(addr: Addr)(using Context): String =
            """ Pickled source path at `addr`."""
            if (ctx.mode.`is`(Mode.ReadPositions)):
                match posUnpicklerOpt:
                case Some(posUnpickler): posUnpickler.sourcePathAt(addr)
                case _: ""
            else: ""

        open def sourceChangeContext(addr: Addr = currentAddr)(using Context): Context =
            """ If currentAddr carries a source path, the current context with
                the source of that path, otherwise the current context itself.
            """
            path = sourcePathAt(addr)
            if (not path.isEmpty):
                sourceFile = ctx.getSource(path)
                match posUnpicklerOpt:
                case Some(posUnpickler) if not sourceFile.initialized:
                    sourceFile.setLineIndicesFromLineSizes(posUnpickler.lineSizes)
                case _: ()
                pickling.println(i"source change at {addr}: {path}")
                ctx.withSource(sourceFile)
            else: ctx

        open def setSpan[T <: untpd.Tree](addr: Addr, tree: T)(using Context): {tree} =
            """ Set position of `tree` at given `addr`."""
            span = spanAt(addr)
            if (span.exists): tree.span := span
            tree

    open class LazyReader[T <: AnyRef](reader: TreeReader, owner: Symbol, mode: Mode, source: SourceFile, op: TreeReader => Context ?=> T) extends Trees.Lazy[T]:
        open def complete(using Context): T =
            pickling.println(i"starting to read at {reader.reader.currentAddr} with owner {owner}")
            atPhaseBeforeTransforms:
                op(reader)(using ctx.withOwner(owner).withModeBits(mode).withSource(source))

    open class OwnerTree(open val addr: Addr, tag: Int, reader: TreeReader, open val end: Addr):
        """ A lazy datastructure that records how definitions are nested in TASTY data.
            The structure is lazy because it needs to be computed only for forward references
            to symbols that happen before the referenced symbol is created (see `symbolAt`).
            Such forward references are rare.

            @param   addr    The address of tree representing an owning definition, NoAddr for root tree
            @param   tag     The tag at `addr`. Used to determine which subtrees to scan for children
                             (i.e. if `tag` is template, don't scan member defs, as these belong already
                              to enclosing class).
            @param   reader  The reader to be used for scanning for children
            @param   end     The end of the owning definition
        """
        private var myChildren: List[OwnerTree] | Null := None

        open def children: List[OwnerTree] =
            """ All definitions that have the definition at `addr` as closest enclosing definition"""
            if (myChildren == None):
                myChildren :=
                    buf = new ListBuffer[OwnerTree]
                    reader.scanTrees(buf, end, if (tag == TEMPLATE): NoMemberDefs else: AllDefs)
                    buf.toList
            myChildren.nn

        open def findOwner(addr: Addr)(using Context): Symbol =
            """ Find the owner of definition at `addr`"""
            def search(cs: List[OwnerTree], current: Symbol): Symbol =
                try:
                    match cs:
                    case ot :: cs1:
                        if (ot.addr.index == addr.index):
                            assert(current.exists, i"no symbol at {addr}")
                            current
                        else if (ot.addr.index < addr.index and addr.index < ot.end.index):
                            search(ot.children, reader.symbolAt(ot.addr))
                        else: search(cs1, current)
                    case Nil: raise new TreeWithoutOwner
                except TreeWithoutOwner as ex:
                    pickling.println(i"no owner for {addr} among {cs}%, %")
                    raise ex

            try: search(children, rootOwner)
            except TreeWithoutOwner as ex:
                pickling.println(s"ownerTree = {ownerTree}")
                raise ex

        override open def toString: String =
            children = myChildren
            s"OwnerTree({addr.index}, {end.index}, {if (children == None): "?" else: children.mkString(" ")})"

object TreeUnpickler:
    sealed trait UnpickleMode
    """ Define the expected format of the tasty bytes
         - TopLevel: Tasty that contains a full class nested in its package
         - Term: Tasty that contains only a term tree
         - TypeTree: Tasty that contains only a type tree or a reference to a type
    """

    object UnpickleMode:
        object TopLevel extends UnpickleMode
        """ Unpickle a full class in some package"""

        object Term extends UnpickleMode
        """ Unpickle as a TermTree"""

        object TypeTree extends UnpickleMode
        """ Unpickle as a TypeTree"""

    @sharable val PoisonTree: tpd.Tree = new EmptyTree
    """ A marker value used to detect cyclic reference while unpickling definitions."""

    type MemberDefMode = Int
    """ An enumeration indicating which subtrees should be added to an OwnerTree."""

    inline val MemberDefsOnly = 0  # add only member defs; skip other statements
    inline val NoMemberDefs = 1  # add only statements that are not member defs
    inline val AllDefs = 2  # add everything
    open class TreeWithoutOwner extends Exception

    val SuppressedApplyToNone: Property.Key[Unit] = Property.Key()
    """ An attachment key indicating that an old-style leading () in a constructor
        call that is followed by a using clause was suppressed.
    """

    val InsertedApplyToNone: Property.Key[Unit] = Property.Key()
    """ An attachment key indicating that a trailing () in a constructor
        call that has otherwise only using clauses was inserted.
    """
