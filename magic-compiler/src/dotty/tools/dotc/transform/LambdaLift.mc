# package dotty.tools.dotc
# package transform
from .MegaPhase import *
from .core.Annotations import Annotation
from .core.Denotations import NonSymSingleDenotation
from .core.DenotTransformers import *
from .core.Symbols import *
from .core.Contexts import *
from .core.Types import *
from .core.Flags import *
from .core.Decorators import *
from .core.StdNames import nme
from .core.Names import *
from .core.NameOps import *
from .core.NameKinds import ExpandPrefixName
from .ExplicitOuter import outer
from .util import Store
from .collection.mutable import HashMap, LinkedHashMap, ListBuffer
from scala.compiletime import uninitialized

object LambdaLift:
    from .ast.tpd import *
    val name: String = "lambdaLift"
    val description: String = "lifts out nested functions to class scope"

    open class Lifter(thisPhase: MiniPhase & DenotTransformer)(using Context):
        """ The core lambda lift functionality."""
        private val outerParam = new HashMap[Symbol, Symbol]
        """ The outer parameter of a constructor"""

        open val liftedDefs: HashMap[Symbol, ListBuffer[Tree]] = new HashMap
        """ Buffers for lifted out classes and methods, indexed by owner"""

        open val deps: Dependencies =
            new Dependencies(ctx.compilationUnit.tpdTree, ctx.withPhase(thisPhase)):
                def isExpr(sym: Symbol)(using Context): Boolean =
                    sym.`is`(Method) or sym.hasAnnotation(defn.ScalaStaticAnnot)

                def enclosure(using Context): Symbol = ctx.owner.enclosingMethodOrStatic

                override def process(tree: Tree)(using Context): Unit =
                    super.process(tree)
                    match tree:
                    case (tree: DefDef) if tree.symbol.isConstructor:
                        match tree.termParamss.head.find(_.name == nme.OUTER):
                        case Some(vdef): outerParam(tree.symbol) := vdef.symbol
                        case _: ()
                    case (tree: Template): liftedDefs(tree.symbol.owner) := new ListBuffer
                    case _: ()
        end deps

        private val proxyMap = new LinkedHashMap[Symbol, Map[Symbol, Symbol]]
        """ A map storing the free variable proxies of functions and classes.
            For every function and class, this is a map from the free variables
            of that function or class to the proxy symbols accessing them.
        """

        open def proxyOf(sym: Symbol, fv: Symbol): Symbol = proxyMap.getOrElse(sym, Map.empty)(fv)
        open def proxies(sym: Symbol): List[Symbol] = deps.freeVars(sym).toList.map(proxyOf(sym, _))

        private def newName(sym: Symbol)(using Context): Name =
            if (sym.isAnonymousFunction and sym.owner.`is`(Method)):
                sym.name.replace:
                    case (name: SimpleName): ExpandPrefixName(sym.owner.name.asTermName, name)
                .freshened
            else: sym.name.freshened

        private def generateProxies()(using Context): Unit =
            for owner in deps.tracked:
                fvs = deps.freeVars(owner).toList
                newFlags = Synthetic | (if (owner.isClass): PrivateParamAccessor else: Param)
                report.debuglog(i"free var proxy of {owner.showLocated}: {fvs}%, %")

                freeProxyPairs =
                    fvs.traverse: fv =>
                        yield:
                            proxyName = newName(fv)

                            proxy =
                                newSymbol(owner, proxyName.asTermName, newFlags, fv.info, coord = fv.coord).enteredAfter(thisPhase)

                            (fv, proxy)

                proxyMap(owner) := freeProxyPairs.toMap

        private def liftedInfo(local: Symbol)(using Context): Type =
            match local.info:
            case MethodTpe(pnames, ptypes, restpe):
                ps = proxies(local)
                MethodType(ps.map(_.name.asTermName) ++ pnames, ps.map(_.info) ++ ptypes, restpe)
            case info: info

        private def liftLocals()(using Context): Unit =
            for (local, lOwner) in deps.logicalOwner:
                val (newOwner, maybeStatic) =
                    if lOwner.`is`(Package): (local.topLevelClass, JavaStatic) else: (lOwner, EmptyFlags)
                # Drop Module because class is no longer a singleton in the lifted context.
                var initFlags := local.flags &~ Module | Private | Lifted | maybeStatic
                if local.`is`(Method):
                    if newOwner.`is`(Trait):
                        # Drop Final when a method is lifted into a trait.
                        # According to the JVM specification, a method declared inside interface cannot have the final flag.
                        # "Methods of interfaces may have any of the flags in Table 4.6-A set except ACC_PROTECTED, ACC_FINAL, ..."
                        # (https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.6)
                        initFlags := initFlags &~ Final
                    else:
                        # Add Final when a method is lifted into a class.
                        initFlags := initFlags | Final

                    # If local was a local method inside an @static method, mark the lifted local as @static as well
                    def isLocalToScalaStatic(sym: Symbol): Boolean =
                        owner = sym.owner
                        owner.`is`(Method) and (owner.hasAnnotation(defn.ScalaStaticAnnot) or isLocalToScalaStatic(owner))

                    if isLocalToScalaStatic(local): local.addAnnotation(Annotation(defn.ScalaStaticAnnot, local.span))
                local.copySymDenotation(owner = newOwner, name = newName(local), initFlags = initFlags, info = liftedInfo(local)).installAfter:
                    thisPhase
            for local in deps.tracked:
                if (not deps.logicalOwner.contains(local)):
                    local.copySymDenotation(info = liftedInfo(local)).installAfter(thisPhase)

        open def currentEnclosure(using Context): Symbol = ctx.owner.enclosingMethodOrClass
        private def inCurrentOwner(sym: Symbol)(using Context) = sym.enclosure == currentEnclosure

        private def proxy(sym: Symbol)(using Context): Symbol =
            def liftedEnclosure(sym: Symbol) = deps.logicalOwner.getOrElse(sym, sym.enclosure)

            def searchIn(enclosure: Symbol): Symbol =
                if (not enclosure.exists):
                    def enclosures(encl: Symbol): List[Symbol] =
                        if (encl.exists): encl :: enclosures(liftedEnclosure(encl)) else: Nil

                    raise:
                        new IllegalArgumentException(i"Could not find proxy for {sym.showDcl} in {sym.ownersIterator.toList}, encl = {currentEnclosure}, owners = {currentEnclosure.ownersIterator.toList}%, %; enclosures = {enclosures(currentEnclosure)}%, %")
                report.debuglog(i"searching for {sym}({sym.owner}) in {enclosure}")
                match proxyMap `get` enclosure:
                case Some(pmap):
                    match pmap `get` sym:
                    case Some(proxy): return proxy
                    case none: ()
                case none: ()
                searchIn(liftedEnclosure(enclosure))

            if (inCurrentOwner(sym)): sym else: searchIn(currentEnclosure)

        open def memberRef(sym: Symbol)(using Context): Tree =
            clazz = sym.enclosingClass

            qual =
                if (clazz.isStaticOwner or ctx.owner.enclosingClass == clazz): singleton(clazz.thisType)
                else:
                    ownerOuterParam =
                        ctx.owner.ownersIterator.filter(_.isConstructor).flatMap(outerParam.get).nextOption()

                    match ownerOuterParam:
                    case Some(param): outer.path(start = Ident(param.termRef), toCls = clazz)
                    case _: outer.path(toCls = clazz)

            thisPhase.transformFollowingDeep(qual.select(sym))

        open def proxyRef(sym: Symbol)(using Context): Tree =
            psym = atPhase(thisPhase)(proxy(sym))
            thisPhase.transformFollowingDeep(if (psym.owner.isTerm): ref(psym) else: memberRef(psym))

        open def addFreeArgs(sym: Symbol, args: List[Tree])(using Context): List[Tree] =
            fvs = deps.freeVars(sym)
            if fvs.nonEmpty: fvs.toList.map(proxyRef(_)) ++ args else: args

        open def addFreeParams(tree: Tree, proxies: List[Symbol])(using Context): Tree =
            match proxies:
            case Nil: tree
            case proxies:
                sym = tree.symbol

                freeParamDefs =
                    proxies.map: proxy =>
                        thisPhase.transformFollowingDeep(ValDef(proxy.asTerm).withSpan(tree.span)).asInstanceOf[ValDef]

                def proxyInit(field: Symbol, param: Symbol) =
                    thisPhase.transformFollowingDeep(memberRef(field).becomes(ref(param)))

                def copyParams(rhs: Tree) =
                    """ Initialize proxy fields from proxy parameters and map `rhs` from fields to parameters"""
                    fvs = deps.freeVars(sym.owner).toList
                    classProxies = fvs.map(proxyOf(sym.owner, _))
                    constrProxies = fvs.map(proxyOf(sym, _))
                    report.debuglog:
                        i"copy params {constrProxies.map(_.showLocated)}%, % to {classProxies.map(_.showLocated)}%, %}}"
                    seq(classProxies.lazyZip(constrProxies).map(proxyInit), rhs)

                match tree:
                case (tree: DefDef):
                    cpy.DefDef(tree)(
                        paramss = tree.termParamss.map(freeParamDefs ++ _),
                        rhs = if (sym.isPrimaryConstructor and not sym.owner.`is`(Trait)): copyParams(tree.rhs) else: tree.rhs
                    )
                case (tree: Template): cpy.Template(tree)(body = freeParamDefs ++ tree.body)

        open def liftDef(tree: MemberDef)(using Context): Tree =
            buf = liftedDefs(tree.symbol.owner)
            thisPhase.transformFollowing(rename(tree, tree.symbol.name)).foreachInThicket(buf += _)
            EmptyTree

        open def needsLifting(sym: Symbol): Boolean = deps.logicalOwner.contains(sym)
        # initialization
        atPhase(thisPhase.next):
            generateProxies()
            liftLocals()
    end Lifter
end LambdaLift

open class LambdaLift extends MiniPhase, IdentityDenotTransformer:
    """ This phase performs the necessary rewritings to eliminate classes and methods
        nested in other methods. In detail:
         1. It adds all free variables of local functions as additional parameters (proxies).
         2. It rebinds references to free variables to the corresponding proxies,
         3. It lifts all local functions and classes out as far as possible, but at least
            to the enclosing class.
         4. It stores free variables of non-trait classes as additional fields of the class.
            The fields serve as proxies for methods in the class, which avoids the need
            of passing additional parameters to these methods.

        A particularly tricky case are local traits. These cannot store free variables
        as field proxies, because LambdaLift runs after Mixin, so the fields cannot be
        expanded anymore. Instead, methods of local traits get free variables of
        the trait as additional proxy parameters. The difference between local classes
        and local traits is illustrated by the two rewritings below.

        ```
           def f(x: Int) = {           def f(x: Int) = new C(x).f2
             class C {          ==>    class C(x$1: Int) {
               def f2 = x                def f2 = x$1
             }                         }
             new C().f2
           }

           def f(x: Int) = {           def f(x: Int) = new C().f2(x)
             trait T {          ==>    trait T
               def f2 = x                def f2(x$1: Int) = x$1
             }                         }
             class C extends T         class C extends T
             new C().f2
           }
        ```
    """
    private val thisPhase: {self} = self
    from .LambdaLift import *
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = LambdaLift.name
    override open def description: String = LambdaLift.description
    override open def relaxedTypingInGroup: Boolean = True
    # Because it adds free vars as additional proxy parameters

    override open def runsAfterGroupsOf: Set[String] = Set(Constructors.name, HoistSuperArgs.name)
    # Constructors has to happen before LambdaLift because the lambda lift logic
    # becomes simpler if it can assume that parameter accessors have already been
    # converted to parameters in super calls. Without this it is very hard to get
    # lambda lift for super calls right. Witness the implementation restrictions to
    # this effect in scalac.

    private var Lifter: Store.Location[Lifter] := uninitialized
    private def lifter(using Context) = ctx.store(Lifter)
    override open def initContext(ctx: FreshContext): Unit = Lifter := ctx.addLocation[Lifter]()

    override open def prepareForUnit(tree: Tree)(using Context): Context =
        ctx.fresh.updateStore(Lifter, new Lifter(thisPhase))

    override open def transformIdent(tree: Ident)(using Context): Tree =
        match tree.tpe:
        case TermRef(prefix, _) as tpe:
            lft = lifter
            if prefix `eq` NoPrefix:
                sym = tree.symbol
                if sym.enclosure != lft.currentEnclosure and not sym.isStatic:
                    (if sym.`is`(Method): lft.memberRef(sym) else: lft.proxyRef(sym)).withSpan(tree.span)
                else if sym.owner.isClass: #[ sym was lifted out ]# ref(sym).withSpan(tree.span)
                else: tree
            else if not prefixIsElidable(tpe): ref(tpe)
            else: tree
        case _: tree

    override open def transformSelect(tree: Select)(using Context): Tree =
        denot = tree.denot
        sym = denot.symbol
        # The Lifter updates the type of symbols using `installAfter` to give them a
        # new `SymDenotation`, but that doesn't affect non-sym denotations, so we
        # reload them manually here.
        # Note: If you tweak this code, make sure to test your changes with
        # `Config.reuseSymDenotations` set to false to exercise this path more.
        if denot.isInstanceOf[NonSymSingleDenotation] and lifter.deps.freeVars(sym).nonEmpty:
            tree.qualifier.select(sym).withSpan(tree.span)
        else: tree

    override open def transformApply(tree: Apply)(using Context): Apply =
        cpy.Apply(tree)(tree.fun, lifter.addFreeArgs(tree.symbol, tree.args)).withSpan(tree.span)

    override open def transformClosure(tree: Closure)(using Context): Closure =
        cpy.Closure(tree)(env = lifter.addFreeArgs(tree.meth.symbol, tree.env))

    override open def transformDefDef(tree: DefDef)(using Context): Tree =
        sym = tree.symbol
        lft = lifter

        paramsAdded =
            if lft.deps.freeVars(sym).nonEmpty: lft.addFreeParams(tree, lft.proxies(sym)).asInstanceOf[DefDef]
            else: tree

        if (lft.needsLifting(sym)): lft.liftDef(paramsAdded) else: paramsAdded

    override open def transformReturn(tree: Return)(using Context): Tree =
        match tree.expr:
        case Block(stats, value): Block(stats, Return(value, tree.`from`)).withSpan(tree.span)
        case _: tree

    override open def transformTemplate(tree: Template)(using Context): Template =
        cls = ctx.owner
        lft = lifter
        impl = lft.addFreeParams(tree, lft.proxies(cls)).asInstanceOf[Template]
        cpy.Template(impl)(body = impl.body ++ lft.liftedDefs.remove(cls).get)

    override open def transformTypeDef(tree: TypeDef)(using Context): Tree =
        if (lifter.needsLifting(tree.symbol)): lifter.liftDef(tree) else: tree
