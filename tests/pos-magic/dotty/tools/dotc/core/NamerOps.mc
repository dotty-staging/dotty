# package dotty.tools
# package dotc
# package core
from Contexts import *
from Symbols import *
from Types import *
from Flags import *
from Scopes import *
from Decorators import *
from Names import *
from NameOps import *
from SymDenotations import LazyType, SymDenotation
from StdNames import nme
from ContextOps import enter
from config import Feature
from reporting import AlreadyDefined
from TypeApplications import EtaExpansion
from collection import mutable
from config.Printers import typr
from rewrites.Rewrites import patch
from util.Spans import Span

object NamerOps:
    """ Operations that are shared between Namer and TreeUnpickler"""
    trait CompleterWithCleanup extends LazyType:
        """ A completer supporting cleanup actions.
            Needed to break the loop between completion of class and companion object.
            If we try to complete the class first, and completion needs the companion
            object (for instance for processing an import) then the companion object
            completion would consult the companion class info for constructor that
            need a constructor proxy in the object. This can lead to a cyclic reference.
            We break the cycle by delaying adding constructor proxies to be a cleanuo
            action instead.
        """
        private var cleanupActions: List[() => Unit] := Nil
        def addCleanupAction(op: () => Unit): Unit = cleanupActions := op :: cleanupActions

        def cleanup(): Unit =
            if cleanupActions.nonEmpty:
                cleanupActions.reverse.foreach(_())
                cleanupActions := Nil
    end CompleterWithCleanup

    def effectiveResultType(ctor: Symbol, paramss: List[List[Symbol]])(using Context): Type =
        """ The type of the constructed instance is returned

            @param ctor the constructor
        """
        match paramss:
        case TypeSymbols(tparams) :: rest:
            addParamRefinements(ctor.owner.typeRef.appliedTo(tparams.map(_.typeRef)), rest)
        case _: addParamRefinements(ctor.owner.typeRef, paramss)

    def addParamRefinements(resType: Type, paramss: List[List[Symbol]])(using Context): Type =
        """ Given a method with tracked term-parameters `p1, ..., pn`, and result type `R`, add the
            refinements R { p1 = p1' } ... { pn = pn' }, where pi' is the TermParamRef
            of the parameter and pi is its name. This matters only under experimental.modularity,
            since without it there are no tracked parameters. Parameter refinements are added for
            constructors and given companion methods.
        """
        paramss.flatten.foldLeft(resType): (rt, param) =>
            if param.`is`(Tracked): RefinedType.precise(rt, param.name, param.termRef) else: rt

    extension (tp: Type):
        def separateRefinements(cls: ClassSymbol, refinements: mutable.LinkedHashMap[Name, Type] | Null)(using Context): Type =
            """ Split dependent class refinements off parent type. Add them to `refinements`,
                unless it is null.
            """
            match tp:
            case RefinedType(tp1, rname, rinfo):
                try: tp1.separateRefinements(cls, refinements)
                finally:
                    if refinements != None:
                        val rinfo1 = rinfo.widenSkolems
                        refinements(rname) :=
                            match refinements.get(rname):
                            case Some(tp): tp & rinfo1
                            case `None`: rinfo1
            case AnnotatedType(tp1, ann) as tp:
                tp.derivedAnnotatedType(tp1.separateRefinements(cls, refinements), ann)
            case (tp: RecType): tp.parent.substRecThis(tp, cls.thisType).separateRefinements(cls, refinements)
            case tp: tp

    def normalizeIfConstructor(paramss: List[List[Symbol]], isConstructor: Boolean, implicitRewritePosition: Option[Span] = `None`)(using Context): List[List[Symbol]] =
        """ If isConstructor, make sure it has at least one non-implicit parameter list
            This is done by adding a () in front of a leading old style implicit parameter,
            or by adding a () as last -- or only -- parameter list if the constructor has
            only using clauses as parameters.

           implicitRewritePosition, if included, will point to where `()` should be added if rewriting
           with -Yimplicit-to-given
        """
        if not isConstructor: paramss
        else:
            match paramss:
            case TypeSymbols(tparams) :: paramss1:
                tparams :: normalizeIfConstructor(paramss1, isConstructor, implicitRewritePosition)
            case TermSymbols(vparam :: _) :: _ if vparam.`is`(Implicit):
                match implicitRewritePosition:
                case Some(position) if ctx.settings.YimplicitToGiven.value: patch(position, "()")
                case _: ()
                Nil :: paramss
            case _:
                if:
                    paramss.forall:
                        case TermSymbols(vparams): vparams.nonEmpty and vparams.head.`is`(Given)
                        case _: True
                : paramss :+ Nil
                else: paramss

    def methodType(paramss: List[List[Symbol]], resultType: Type, isJava: Boolean = False)(using Context): Type =
        """ The method type corresponding to given parameters and result type"""
        def recur(paramss: List[List[Symbol]]): Type =
            match (paramss: @unchecked):
            case Nil: resultType
            case TermSymbols(params) :: paramss1:
                val make =
                    if params.isEmpty: MethodType.companion(False, False)
                    else:
                        MethodType.companion(
                            isContextual = params.head.`is`(Given),
                            isImplicit = params.head.`is`(Implicit)
                        )

                if isJava:
                    for param in params: if param.info.isDirectRef(defn.ObjectClass): param.info := defn.AnyType
                make.fromSymbols(params, recur(paramss1))
            case TypeSymbols(tparams) :: paramss1: PolyType.fromParams(tparams, recur(paramss1))

        if paramss.isEmpty: ExprType(resultType) else: recur(paramss)
    end methodType

    def adjustModuleCompleter(completer: LazyType, name: Name)(using Context): LazyType =
        """ Add moduleClass or sourceModule functionality to completer
            for a module or module class
        """
        val scope = ctx.effectiveScope
        if name.isTermName: completer.withModuleClass(findModuleBuddy(name.moduleClassName, scope))
        else: completer.withSourceModule(findModuleBuddy(name.sourceModuleName, scope))

    def findModuleBuddy(name: Name, scope: Scope, alternate: Name = EmptyTermName)(using Context): Symbol =
        """ Find moduleClass/sourceModule in effective scope"""
        var it := scope.lookupAll(name).filter(_.`is`(Module))
        if not alternate.isEmpty: it ++= scope.lookupAll(alternate).filter(_.`is`(Module))
        if it.hasNext: it.next() else: NoSymbol.assertingErrorsReported(em"no companion {name} in {scope}")

    private val NoConstructorProxyNeededFlags = Abstract | Trait | Case | Synthetic | Module | Invisible
    """ If a class has one of these flags, it does not get a constructor companion"""

    private val ConstructorCompanionFlags = Synthetic | PhantomSymbol
    """ The flags of a constructor companion"""

    val ApplyProxyFlags = Synthetic | PhantomSymbol | Inline | Method
    """ The flags of an `apply` method that serves as a constructor proxy"""

    private def underlyingStableClassRef(tp: Type)(using Context): TypeRef | {NoType} =
        """ If this is a reference to a class and the reference has a stable prefix, the reference
            otherwise NoType
        """
        match tp:
        case EtaExpansion(tp1): underlyingStableClassRef(tp1)
        case _:
            match tp.underlyingClassRef(refinementOK = False):
            case (ref: TypeRef) if ref.prefix.isStable: ref
            case _: NoType

    def needsConstructorProxies(sym: Symbol)(using Context): Boolean =
        """ Does symbol `sym` need constructor proxies to be generated?"""
        sym.isClass and not sym.flagsUNSAFE.isOneOf(NoConstructorProxyNeededFlags) and not sym.isAnonymousClass
        or sym.isType and sym.`is`(Exported) and underlyingStableClassRef(sym.info.loBound).exists

    class ApplyProxyCompleter(constr: Symbol)(using Context) extends LazyType:
        def complete(denot: SymDenotation)(using Context): Unit = denot.info := constr.info
    """ The completer of a constructor proxy apply method"""

    def addConstructorApplies(scope: MutableScope, cls: ClassSymbol, modcls: ClassSymbol)(using Context): {scope} =
        """ Add constructor proxy apply methods to `scope`. Proxies are for constructors
            in `cls` and they reside in `modcls`.
        """
        def proxy(constr: Symbol): Symbol =
            var flags := ApplyProxyFlags | (constr.flagsUNSAFE & AccessFlags)
            if cls.`is`(Protected) and not modcls.`is`(Protected): flags |= Protected
            newSymbol(modcls, nme.apply, flags, ApplyProxyCompleter(constr), cls.privateWithin, constr.coord)

        def doAdd() = for dcl in cls.info.decls: if dcl.isConstructor: scope.enter(proxy(dcl))
        match cls.infoOrCompleter:
        case (completer: CompleterWithCleanup) if cls.`is`(Touched):
            # Taking the info would lead to a cyclic reference here - delay instead until cleanup of `cls`
            completer.addCleanupAction(doAdd)
        case _: doAdd()
        scope
    end addConstructorApplies

    def constructorCompanionCompleter(cls: ClassSymbol)(modul: TermSymbol, modcls: ClassSymbol)(using Context): LazyType =
        """ The completer of a constructor companion for class `cls`, where
            `modul` is the companion symbol and `modcls` is its class.
        """
        local:
            class _anonymous_ extends LazyType, SymbolLoaders.SecondCompleter:
                def complete(denot: SymDenotation)(using Context): Unit =
                    val prefix = modcls.owner.thisType
                    denot.info :=
                        ClassInfo(
                            prefix,
                            modcls,
                            defn.AnyType :: Nil,
                            addConstructorApplies(newScope, cls, modcls),
                            TermRef(prefix, modul)
                        )

            _anonymous_()
        .withSourceModule(modul)

    def classConstructorCompanion(cls: ClassSymbol)(using Context): TermSymbol =
        """ A new symbol that is the constructor companion for class `cls`"""
        var flags := ConstructorCompanionFlags
        if cls.`is`(Protected): flags |= Protected

        val companion =
            newModuleSymbol(
                cls.owner,
                cls.name.toTermName,
                flags,
                flags,
                constructorCompanionCompleter(cls),
                cls.privateWithin,
                cls.coord,
                cls.compUnitInfo
            )

        companion.moduleClass.registerCompanion(cls)
        cls.registerCompanion(companion.moduleClass)
        companion

    def typeConstructorCompanion(tsym: Symbol, prefix: Type, proxy: Symbol)(using Context): TermSymbol =
        inline def core = ConstructorCompanionFlags | StableRealizable | Method
        inline def flags = if tsym.`is`(Exported): core | Exported else: core
        newSymbol(
            tsym.owner,
            tsym.name.toTermName,
            flags,
            ExprType(prefix.select(proxy)),
            coord = tsym.coord
        )

    def addConstructorProxies(cls: ClassSymbol)(using Context): Unit =
        """ Add all necessary constructor proxy symbols for members of class `cls`. This means:

             - if a member is a class, or type alias, that needs a constructor companion, add one,
               provided no member with the same name exists.
             - if `cls` is a companion object of a class that needs a constructor companion,
               and `cls` does not already define or inherit an `apply` method,
               add `apply` methods for all constructors of the companion class.
        """
        def memberExists(cls: ClassSymbol, name: TermName): Boolean =
            cls.baseClasses.exists(_.info.decls.lookupEntry(name) != None)

        for mbr in cls.info.decls:
            if needsConstructorProxies(mbr):
                match mbr:
                case (mbr: ClassSymbol):
                    if not mbr.unforcedRegisteredCompanion.exists and not memberExists(cls, mbr.name.toTermName):
                        classConstructorCompanion(mbr).entered
                case _:
                    match (underlyingStableClassRef(mbr.info.loBound): @unchecked):
                    case (ref: TypeRef):
                        val proxy = ref.symbol.registeredCompanion
                        if proxy.`is`(PhantomSymbol) and not memberExists(cls, mbr.name.toTermName):
                            typeConstructorCompanion(mbr, ref.prefix, proxy).entered
        if cls.`is`(Module) and needsConstructorProxies(cls.linkedClass) and not memberExists(cls, nme.apply):
            addConstructorApplies(cls.info.decls.openForMutations, cls.linkedClass.asClass, cls)
    end addConstructorProxies

    def makeConstructorCompanion(modul: TermSymbol, cls: ClassSymbol)(using Context): Unit =
        """ Turn `modul` into a constructor companion for class `cls`"""
        val modcls = modul.moduleClass.asClass
        modul.setFlag(ConstructorCompanionFlags)
        modcls.setFlag(ConstructorCompanionFlags)
        modcls.info := constructorCompanionCompleter(cls)(modul, modcls)
        cls.registeredCompanion := modcls
        modcls.registeredCompanion := cls

    def linkConstructorParams(sym: Symbol)(using Context): Context =
        """ For secondary constructors, make it known in the context that their type parameters
            are aliases of the class type parameters.
            @return  if `sym` is a secondary constructor, a fresh context that
                     contains GADT constraints linking the type parameters.
        """
        if sym.isConstructor and not sym.isPrimaryConstructor:
            match sym.rawParamss:
            case ((tparam :: _) as tparams) :: _ if tparam.isType:
                val rhsCtx = ctx.fresh.setFreshGADTBounds
                linkConstructorParams(sym, tparams, rhsCtx)
                rhsCtx
            case _: ctx
        else: ctx

    def linkConstructorParams(sym: Symbol, tparams: List[Symbol], rhsCtx: Context)(using Context): Unit =
        """ For secondary constructor `sym`, make it known in the given context `rhsCtx`
            that their type parameters are aliases of the class type parameters. This is done
            by (ab?)-using GADT constraints. See pos/i941.scala.
        """
        rhsCtx.gadtState.addToConstraint(tparams)
        tparams.lazyZip(sym.owner.typeParams).foreach: (psym, tparam) =>
            val tr = tparam.typeRef
            rhsCtx.gadtState.addBound(psym, tr, isUpper = False)
            rhsCtx.gadtState.addBound(psym, tr, isUpper = True)

    def addContextBoundCompanionFor(tsym: Symbol, witnessNames: List[TermName], params: List[Symbol])(using Context): Unit =
        """ Create a context-bound companion for type symbol `tsym`, which has a context
            bound that defines a set of witnesses with names `witnessNames`.

            @param params  If `tsym` is a type parameter, a list of parameter symbols
                           that includes all witnesses, otherwise the empty list.

            The context-bound companion has as name the name of `tsym` translated to
            a term name. We create a synthetic val of the form

              val A: `<context-bound-companion>`[witnessRef1] & ... & `<context-bound-companion>`[witnessRefN]

            where

                <context-bound-companion> is the CBCompanion type created in Definitions
                withnessRefK is a reference to the K'th witness.

            The companion has the same access flags as the original type.
        """
        val prefix = ctx.owner.thisType
        val companionName = tsym.name.toTermName

        val witnessRefs =
            if params.nonEmpty:
                witnessNames.map(witnessName => prefix.select(params.find(_.name == witnessName).get))
            else: witnessNames.map(TermRef(prefix, _))

        val cbtype = witnessRefs.map(defn.CBCompanion.typeRef.appliedTo).reduce(AndType.apply)

        val cbc =
            newSymbol(
                ctx.owner,
                companionName,
                (tsym.flagsUNSAFE & (AccessFlags)).toTermFlags | Synthetic,
                cbtype
            )

        typr.println(s"context bound companion created {cbc} for {witnessNames} in {ctx.owner}")
        ctx.enter(cbc)
    end addContextBoundCompanionFor

    def addContextBoundCompanions(cls: ClassSymbol)(using Context): Unit =
        """ Add context bound companions to all context-bound types declared in
            this class. This assumes that these types already have their
            WitnessNames annotation set even before they are completed. This is
            the case for unpickling but currently not for Namer. So the method
            is only called during unpickling.
        """
        for sym in cls.info.decls:
            if sym.isType and not sym.isClass:
                for ann in sym.annotationsUNSAFE:
                    if ann.symbol == defn.WitnessNamesAnnot:
                        match ann.tree:
                        case ast.tpd.WitnessNamesAnnot(witnessNames): addContextBoundCompanionFor(sym, witnessNames, Nil)

    def addDummyTermCaptureParam(param: Symbol)(using Context): Unit =
        """ Add a dummy term symbol for a type def that has capture parameter flag.
            The dummy symbol has the same name as the original type symbol and is stable.
            The underlying info stores the corresponding type reference.

            @param param the original type symbol of the capture parameter
        """
        val name = param.name.toTermName
        val preExisting = ctx.effectiveScope.lookup(name)
        if preExisting.exists:
            report.error(AlreadyDefined(name, param.owner, preExisting, addingCaptureSet = True), param.srcPos)
        else:
            val flags = (param.flagsUNSAFE & AccessFlags).toTermFlags | CaptureParam
            val dummy = newSymbol(param.owner, name, flags, param.typeRef)
            typr.println(i"Adding dummy term symbol {dummy} for {param}, flags = {flags}")
            ctx.enter(dummy)

    extension (tp: Type):
        def suppressIntoIfParam(sym: Symbol)(using Context): Type =
            if sym.isOneOf(TermParamOrAccessor): TypeOps.suppressInto(tp) else: tp
        """ if `sym` is a term parameter or parameter accessor, map all occurrences of
            `into[T]` in its type to `T @$into`.
        """
end NamerOps
