# package dotty.tools
# package dotc
# package transform
from .core import *
from .Symbols import *
from .Contexts import *
from .Types import *
from .Flags import *
from .Decorators import *
from .collection.mutable import LinkedHashMap, LinkedHashSet
from .annotation import constructorOnly
from scala.compiletime import uninitialized
from .dotty.tools.backend.sjs.JSDefinitions import jsdefn

abstract class Dependencies(root: ast.tpd.Tree, @constructorOnly rootContext: Context):
    """ Exposes the dependencies of the `root` tree in three functions or maps:
        `freeVars`, `tracked`, and `logicalOwner`.
    """
    from .ast.tpd import *

    #[protected]# def isExpr(sym: Symbol)(using Context): Boolean
    """ The symbol is a method or a lazy val that will be mapped to a method"""

    #[protected]# def enclosure(using Context): Symbol
    """ The closest enclosing symbol in the current context for which `isExpr` is true"""

    open def freeVars(sym: Symbol): collection.Set[Symbol] = free.getOrElse(sym, Set.empty)
    """ The set of free variables of a function, including free variables of its callees"""

    open def tracked: Iterable[Symbol] = free.keys
    """ The set of functions that have free variables, i.e for which `freeVars` is non-empty"""

    open def logicalOwner: collection.Map[Symbol, Symbol] = logicOwner
    """ The outermost class that captures all free variables of a function
        that are captured by enclosing classes (this means that the function could
        be placed in that class without having to add more environment parameters)
    """

    private type SymSet = LinkedHashSet[Symbol]

    private val free: LinkedHashMap[Symbol, SymSet] = new LinkedHashMap
    """ A map storing free variables of functions and classes"""

    private val called = new LinkedHashMap[Symbol, SymSet]
    """ A hashtable storing calls between functions"""

    private val logicOwner = new LinkedHashMap[Symbol, Symbol]
    """ A map from local methods and classes to the owners to which they will be lifted as members.
        For methods and classes that do not have any dependencies this will be the enclosing package.
        Symbols with packages as lifted owners will be subsequently represented as static
        members of their toplevel class, unless their enclosing class was already static.
        Note: During tree transform (which runs at phase LambdaLift + 1), logicOwner
        is also used to decide whether a method had a term owner before.
    """

    private var changedFreeVars: Boolean := uninitialized
    """ A flag to indicate whether new free variables have been found"""

    private var changedLogicOwner: Boolean := uninitialized
    """ A flag to indicate whether lifted owners have changed"""

    private def newSymSet: LinkedHashSet[Symbol] = new LinkedHashSet[Symbol]

    private def symSet(f: LinkedHashMap[Symbol, SymSet], sym: Symbol): SymSet =
        f.getOrElseUpdate(sym, newSymSet)

    private def isLocal(sym: Symbol)(using Context): Boolean =
        """ A symbol is local if it is owned by a term or a local trait,
            or if it is a constructor of a local symbol.
            Note: we count members of local traits as local since their free variables
            have to be passed on from their callers. By contrast, class members get their
            free variable proxies from their enclosing class.
        """
        owner = sym.maybeOwner
        owner.isTerm or owner.`is`(Trait) and isLocal(owner) or sym.isConstructor and isLocal(owner)

    private def narrowLogicOwner(sym: Symbol, owner: Symbol)(using Context): Unit =
        """ Set `logicOwner(sym)` to `owner` if `owner` is more deeply nested
            than the previous value of `logicOwner(sym)`.
        """
        if sym.maybeOwner.isTerm and owner.isProperlyContainedIn(logicOwner(sym)) and owner != sym:
            report.log(i"narrow lifted {sym} to {owner}")
            changedLogicOwner := True
            logicOwner(sym) := owner

    private def markFree(sym: Symbol, enclosure: Symbol)(using Context): Symbol =
        """ Mark symbol `sym` as being free in `enclosure`, unless `sym` is defined
            in `enclosure` or there is an intermediate class properly containing `enclosure`
            in which `sym` is also free. Also, update `logicOwner` of `enclosure` so
            that `enclosure` can access `sym`, or its proxy in an intermediate class.
            This means:

              1. If there is an intermediate class in which `sym` is free, `enclosure`
                 must be contained in that class (in order to access the `sym proxy stored
                 in the class).

              2. If there is no intermediate class, `enclosure` must be contained
                 in the class enclosing `sym`.

            @return  If there is a non-trait class between `enclosure` and
                     the owner of `sym`, the largest such class.
                     Otherwise, if there is a trait between `enclosure` and
                     the owner of `sym`, the largest such trait.
                     Otherwise, NoSymbol.

            @pre sym.owner.isTerm, (enclosure.isMethod || enclosure.isClass)

            The idea of `markFree` is illustrated with an example:

            def f(x: int) = {
              class C {
                class D {
                  val y = x
                }
              }
            }

            In this case `x` is free in the primary constructor of class `C`.
            but it is not free in `D`, because after lambda lift the code would be transformed
            as follows:

            def f(x$0: int) {
              class C(x$0: int) {
                val x$1 = x$0
                class D {
                  val y = outer.x$1
                }
              }
            }
        """
        from .Dependencies import NoPath
        try:
            if not enclosure.exists: raise NoPath()
            if enclosure == sym.enclosure: NoSymbol
            else:
                def nestedInConstructor(sym: Symbol): Boolean =
                    """ is sym a constructor or a term that is nested in a constructor?"""
                    sym.isConstructor or sym.isTerm and nestedInConstructor(sym.enclosure)

                report.debuglog:
                    i"mark free: {sym.showLocated} with owner {sym.maybeOwner} marked free in {enclosure}"

                intermediate =
                    if enclosure.`is`(PackageClass): enclosure
                    else if enclosure.isConstructor: markFree(sym, enclosure.owner.enclosure)
                    else: markFree(sym, enclosure.enclosure)

                if intermediate.exists: narrowLogicOwner(enclosure, intermediate)
                if not intermediate.isRealClass or nestedInConstructor(enclosure):
                    # Constructors and methods nested inside traits get the free variables
                    # of the enclosing trait or class.
                    # Conversely, local traits do not get free variables.
                    # Methods inside constructors also don't have intermediates,
                    # need to get all their free variables passed directly.
                    if not enclosure.`is`(Trait):
                        if symSet(free, enclosure).add(sym):
                            changedFreeVars := True
                            report.log(i"{sym} is free in {enclosure}")
                if intermediate.isRealClass: intermediate
                else if enclosure.isRealClass: enclosure
                else if intermediate.isClass: intermediate
                else if enclosure.isClass: enclosure
                else: NoSymbol
        except NoPath as ex:
            println(i"error lambda lifting {ctx.compilationUnit}: {sym} is not visible from {enclosure}")
            raise ex

    private def markCalled(callee: Symbol, caller: Symbol)(using Context): Unit =
        report.debuglog(i"mark called: {callee} of {callee.owner} is called by {caller} in {caller.owner}")
        assert(isLocal(callee))
        symSet(called, caller) += callee

    #[protected]# open def process(tree: Tree)(using Context) =
        sym = tree.symbol

        def narrowTo(thisClass: ClassSymbol) =
            enclMethod = enclosure
            enclClass = enclMethod.enclosingClass
            narrowLogicOwner(enclMethod, if enclClass.isContainedIn(thisClass): thisClass else: enclClass)  # unknown this reference, play it safe and assume the narrowest possible owner

        def setLogicOwner(local: Symbol) =
            """ Set the first owner of a local method or class that's nested inside a term.
                This is either the enclosing package or the enclosing class. If the former,
                the method will be be translated to a static method of its toplevel class.
                In that case, we might later re-adjust the owner to a nested class via
                `narrowTo` when we see that the method refers to the this-type of that class.
                We choose the enclosing package when there's something potentially to gain from this
                and when it is safe to do so
            """
            encClass = local.owner.enclosingClass

            # When to prefer the enclosing class over the enclosing package:
            # In Scala.js, never hoist anything. This is particularly important for:
            # - members of DynamicImportThunk subclasses: moving code across the
            #   boundaries of a DynamicImportThunk changes the dynamic and static
            #   dependencies between ES modules, which is forbidden by spec; and
            # - anonymous function defs (and their adapted variants): the backend
            #   must be able to find them in the same class as the corresponding
            #   Closure nodes, because it forcibly inlines them in the generated
            #   js.Closure's.
            # We let the Scala.js optimizer deal with removing unneeded captured
            # references, such as `this` pointers.

            # If class is not static, we try to hoist the method out of
            # the class to avoid the outer pointer.

            # If class is nested in an outer object, we prefer to leave the method in the class,
            # since putting it in the outer object makes access more complicated

            # If class is an outermost object we also want to avoid making the
            # method static since that could cause deadlocks in interacting
            # with class initialization. See deadlock.scala
            preferEncClass =
                ctx.settings.scalajs.value
                or encClass.isStatic and (encClass.isProperlyContainedIn(local.topLevelClass) or encClass.`is`(ModuleClass, butNot = Package)) and (not sym.isAnonymousFunction or sym.owner.ownersIterator.exists(_.isConstructor))

            # The previous conditions mean methods in static objects and nested static classes
            # don't get lifted out to be static. In general it is prudent to do that. However,
            # for anonymous functions, we prefer them to be static because that means lambdas
            # are memoized and can be serialized even if the enclosing object or class
            # is not serializable. See run/lambda-serialization-gc.scala and run/i19224.scala.
            # On the other hand, we don't want to lift anonymous functions from inside the
            # object or class constructor to be static since that can cause again deadlocks
            # by its interaction with class initialization. See run/deadlock.scala, which works
            # in Scala 3 but deadlocks in Scala 2.

            logicOwner(sym) := if preferEncClass: encClass else: local.enclosingPackageClass

        match tree:
        case (tree: Ident):
            if isLocal(sym):
                if isExpr(sym): markCalled(sym, enclosure)
                else if sym.isTerm: markFree(sym, enclosure)

            def captureImplicitThis(x: Type): Unit =
                match x:
                case TermRef(x, _) as tr if not tr.termSymbol.isStatic: captureImplicitThis(x)
                case (x: ThisType) if not x.tref.typeSymbol.isStaticOwner: narrowTo(x.tref.typeSymbol.asClass)
                case _: ()

            captureImplicitThis(tree.tpe)
        case (tree: Select):
            if isExpr(sym) and isLocal(sym): markCalled(sym, enclosure)
            else if sym.isConstructor and tree.qualifier.isInstanceOf[Super]:
                # Super-call to a parent constructor (e.g. `super(args)` in the body of a
                # local class's primary constructor, after Constructors phase has moved
                # parent constructor calls into the constructor body). We track this as
                # a call edge so that free variables of the parent constructor are
                # propagated to this constructor. See i25943.
                symSet(called, enclosure) += sym
        case (tree: New):
            constr = tree.tpe.typeSymbol.primaryConstructor
            if constr.exists: symSet(called, enclosure) += constr
        case (tree: This): narrowTo(tree.symbol.asClass)
        case (tree: MemberDef) if isExpr(sym) and sym.owner.isTerm: setLogicOwner(sym)
        # this will make methods in supercall constructors of top-level classes owned
        # by the enclosing package, which means they will be static.
        # On the other hand, all other methods will be indirectly owned by their
        # top-level class. This avoids possible deadlocks when a static method
        # has to access its enclosing object from the outside.
        case (tree: DefDef) if sym.isPrimaryConstructor and isLocal(sym.owner) and not sym.owner.`is`(Trait):
            # add a call edge from the constructor of a local non-trait class to
            # the class itself. This is done so that the constructor inherits
            # the free variables of the class.
            symSet(called, sym) += sym.owner
        case (tree: TypeDef) if sym.owner.isTerm: setLogicOwner(sym)
        case _: ()
    end process

    private class CollectDependencies extends TreeTraverser:
        def traverse(tree: Tree)(using Context) =
            try:
                process(tree)
                traverseChildren(tree)
            except Exception as ex:
                println(i"{ex} while traversing {tree}")
                raise ex

    private def computeFreeVars()(using Context): Unit =
        """ Compute final free variables map `fvs by closing over caller dependencies."""
        while:
            changedFreeVars := False
            for caller in called.keys:
                for callee in called(caller):
                    for fvs in free `get` callee:
                        for fv in fvs: markFree(fv, caller)
            changedFreeVars
        : ()

    private def computeLogicOwners()(using Context): Unit =
        """ Compute final logicOwner map by closing over caller dependencies"""
        while:
            changedLogicOwner := False
            for caller in called.keys:
                for callee in called(caller):
                    normalizedCallee = callee.skipConstructor
                    calleeOwner = normalizedCallee.owner
                    # methods nested inside local trait methods cannot be lifted out
                    # beyond the trait. Note that we can also call a trait method through
                    # a qualifier; in that case no restriction to lifted owner arises.
                    if calleeOwner.isTerm: narrowLogicOwner(caller, logicOwner(normalizedCallee))
                    else if caller.isContainedIn(calleeOwner): narrowLogicOwner(caller, calleeOwner)
            changedLogicOwner
        : ()

    # initialization
    inContext(rootContext):
        CollectDependencies().traverse(root)
        computeFreeVars()
        computeLogicOwners()

object Dependencies:
    private class NoPath extends Exception
end Dependencies
