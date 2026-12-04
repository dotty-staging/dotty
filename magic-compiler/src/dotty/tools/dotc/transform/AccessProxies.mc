# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Names import *
from .NameOps import *
from .Decorators import *
from .Types import *
from .util.Spans import Span
from .config.Printers import transforms
from .Annotations import ExperimentalAnnotation

abstract class AccessProxies:
    """ A utility class for generating access proxies. Currently used for
        inline accessors and protected accessors.
    """
    from .ast.tpd import *
    from .AccessProxies import *

    private val accessedBy = MutableSymbolMap[Symbol]()
    """ accessor -> accessed"""

    #[protected]# open def passReceiverAsArg(accessorName: Name)(using Context): Boolean = False
    """ Given the name of an accessor, is the receiver of the call to accessed obtained
        as a parameterer?
    """

    private def accessorDefs(cls: Symbol)(using Context): Iterator[DefDef] =
        """ The accessor definitions that need to be added to class `cls`"""
        [accessorDef(accessor, accessed) for accessor in cls.info.decls.iterator for accessed in accessedBy.get(accessor)]

    #[protected]# open def accessorDef(accessor: Symbol, accessed: Symbol)(using Context): DefDef =
        DefDef(accessor.asTerm, prefss =>
            def numTypeParams =
                match accessed.info:
                case (info: PolyType): info.paramNames.length
                case _: 0

            val (targs, argss) = splitArgs(prefss)
            val (accessRef, forwardedTpts, forwardedArgss) =
                if passReceiverAsArg(accessor.name):
                    if accessed.owner.`is`(Package) or accessed.owner.isPackageObject:
                        (ref(accessed), targs.takeRight(numTypeParams), argss.tail)
                    else: (argss.head.head.select(accessed), targs.takeRight(numTypeParams), argss.tail)
                else:
                    (if (accessed.isStatic): ref(accessed) else: ref(TermRef(accessor.owner.thisType, accessed)), targs, argss)

            rhs =
                if (accessor.name.isSetterName and forwardedArgss.nonEmpty and forwardedArgss.head.nonEmpty):
                    #[ defensive conditions ]# accessRef.becomes(forwardedArgss.head.head)
                else:
                    accessRef.appliedToTypeTrees(forwardedTpts).appliedToArgss(forwardedArgss).etaExpandCFT(using ctx.withOwner(accessor))

            rhs.withSpan(accessed.span)
        )

    open def addAccessorDefs(cls: Symbol, body: List[Tree])(using Context): List[Tree] =
        """ Add all needed accessors to the `body` of class `cls`"""
        accDefs = accessorDefs(cls).toList
        transforms.println(i"add accessors for {cls}: {accDefs}%, %")
        if (accDefs.isEmpty): body else: body ++ accDefs

    trait Insert:
        from .ast.tpd import *

        def accessorNameOf(name: TermName, site: Symbol)(using Context): TermName
        """ The name of the accessor for definition with given `name` in given `site`"""

        def needsAccessor(refTree: RefTree | Apply | TypeApply)(using Context): Boolean

        open def ifNoHost(reference: RefTree)(using Context): Tree =
            assert(False, i"no host found for {reference} with {reference.symbol.showLocated} from {ctx.owner}")
            reference

        private def newAccessorSymbol(owner: Symbol, name: TermName, info: Type, accessed: Symbol)(using Context): TermSymbol =
            """ A fresh accessor symbol"""
            sym = newSymbol(owner, name, Synthetic | Method, info, coord = accessed.span).entered
            if accessed.`is`(Private): sym.setFlag(Final)
            else if sym.allOverriddenSymbols.exists(not _.`is`(Deferred)): sym.setFlag(Override)
            if accessed.`is`(Erased): sym.setFlag(Erased)
            ExperimentalAnnotation.copy(accessed).foreach(sym.addAnnotation)
            sym

        #[protected]# open def accessorSymbol(owner: Symbol, accessorName: TermName, accessorInfo: Type, accessed: Symbol)(using Context): Symbol =
            """ An accessor symbol, create a fresh one unless one exists already"""
            def refersToAccessed(sym: Symbol) = accessedBy.get(sym).contains(accessed)
            owner.info.decl(accessorName).suchThat(refersToAccessed).symbol.orElse:
                acc = newAccessorSymbol(owner, accessorName, accessorInfo, accessed)
                accessedBy(acc) := accessed
                acc

        private def rewire(reference: RefTree, accessor: Symbol)(using Context): Tree =
            """ Rewire reference to refer to `accessor` symbol"""
            reference.matchWith:
                case Select(qual, _) if qual.tpe.derivesFrom(accessor.owner): qual.select(accessor)
                case _: ref(accessor)
            .withSpan(reference.span)

        open def useSetter(getterRef: Tree)(using Context): Tree =
            """ Given a reference to a getter accessor, the corresponding setter reference"""
            match getterRef:
            case (getterRef: RefTree):
                getter = getterRef.symbol.asTerm
                accessed = accessedBy(getter)
                setterName = getter.name.setterName

                def toSetterInfo(getterInfo: Type): Type =
                    match getterInfo:
                    case (getterInfo: LambdaType):
                        getterInfo.derivedLambdaType(resType = toSetterInfo(getterInfo.resType))
                    case _: MethodType(getterInfo :: Nil, defn.UnitType)

                setterInfo = toSetterInfo(getter.info.widenExpr)
                setter = accessorSymbol(getter.owner, setterName, setterInfo, accessed)
                rewire(getterRef, setter)
            case Apply(fn, args): cpy.Apply(getterRef)(useSetter(fn), args)
            case TypeApply(fn, args): cpy.TypeApply(getterRef)(useSetter(fn), args)

        open def useAccessor(reference: RefTree)(using Context): Tree =
            """ Create an accessor unless one exists already, and replace the original
                access with a reference to the accessor.

                @param reference    The original reference to the non-public symbol
            """
            accessed = reference.symbol.asTerm
            var accessorClass := hostForAccessorOf(accessed: Symbol)
            if (accessorClass.exists):
                if accessorClass.`is`(Package): accessorClass := ctx.owner.topLevelClass
                accessorName = accessorNameOf(accessed.name, accessorClass)
                accessorInfo = accessed.info.ensureMethodic.asSeenFrom(accessorClass.thisType, accessed.owner)
                accessor = accessorSymbol(accessorClass, accessorName, accessorInfo, accessed)
                rewire(reference, accessor)
            else: ifNoHost(reference)

        open def accessorIfNeeded(tree: Tree)(using Context): Tree =
            """ Replace tree with a reference to an accessor if needed"""
            match tree:
            case (tree: RefTree) if needsAccessor(tree):
                if (tree.symbol.isConstructor):
                    report.error(
                        "Cannot use private constructors in inline methods. You can use @publicInBinary to make constructor accessible in inline methods.",
                        tree.srcPos
                    )
                    tree  # TODO: create a proper accessor for the private constructor
                else: useAccessor(tree)
            case _: tree

object AccessProxies:
    def hostForAccessorOf(accessed: Symbol)(using Context): Symbol =
        """ Where an accessor for the `accessed` symbol should be placed.
            This is the closest enclosing class that has `accessed` as a member.
        """
        def recur(cls: Symbol): Symbol =
            if (not cls.exists): NoSymbol
            else if ((cls.derivesFrom(accessed.protectedOwner) and not (accessed.`is`(Private) and (cls `ne` accessed.owner))) or cls.companionModule.moduleClass == accessed.owner):
                cls
            else: recur(cls.owner)

        recur(ctx.owner)
