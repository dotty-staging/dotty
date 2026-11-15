# package dotty.tools.dotc
# package transform
from core import *
from MegaPhase import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.StdNames import *
from ast import *
from Flags import *
from Names import Name
from NameOps import *
from NameKinds import FieldName, ExplicitFieldName
from Symbols import *
from Decorators import *
from DenotTransformers import *
from collection import mutable
from Types import *

object Constructors:
    val name: String = "constructors"
    val description: String = "collect initialization code in primary constructors"

class Constructors extends MiniPhase, IdentityDenotTransformer:
    """ This transform
         - moves initializers from body to constructor.
         - makes all supercalls explicit
         - also moves private fields that are accessed only from constructor
           into the constructor if possible.
    """
    private val thisPhase: {self} = self
    from tpd import *
    override def phaseName: String = Constructors.name
    override def description: String = Constructors.description
    override def runsAfter: Set[String] = Set(HoistSuperArgs.name)
    override def runsAfterGroupsOf: Set[String] = Set(Memoize.name)

    # Memoized needs to be finished because we depend on the ownerchain after Memoize
    # when checking whether an ident is an access in a constructor or outside it.
    # This test is done in the right-hand side of a value definition. If Memoize
    # was in the same group as Constructors, the test on the rhs ident would be
    # performed before the rhs undergoes the owner change. This would lead
    # to more symbols being retained as parameters. Test case in run/capturing.scala.

    private val retainedPrivateVals = mutable.Set.empty[Symbol]
    """ The private vals that are known to be retained as class fields"""

    private val seenPrivateVals = mutable.Set.empty[Symbol]
    """ The private vals whose definition comes before the current focus"""

    # Collect all private parameter accessors and value definitions that need
    # to be retained. There are several reasons why a parameter accessor or
    # definition might need to be retained:
    # 1. It is accessed after the constructor has finished
    # 2. It is accessed before it is defined
    # 3. It is accessed on an object other than `this`
    # 4. It is a mutable parameter accessor
    # 5. It is has a wildcard initializer `_`
    private def markUsedPrivateSymbols(tree: RefTree)(using Context): Unit =
        val sym = tree.symbol
        def retain() = retainedPrivateVals.add(sym)
        if (sym.exists and sym.owner.isClass and mightBeDropped(sym)):
            val owner = sym.owner.asClass
            match tree:
            case Ident(_) | Select(This(_), _):
                val method = ctx.owner.enclosingMethod

                # template exprs are moved below to constructor; lifted anonfun takes captured env as an arg
                def checkAnonFun(meth: Symbol): Boolean =
                    meth.isAnonymousFunction and:
                        val owner = meth.owner
                        owner.isLocalDummy or owner.owner == sym.owner and not owner.isOneOf(MethodOrLazy)
                        or checkAnonFun(owner.enclosingMethod)

                # restriction on module because lambdalift doesn't transform correctly (to do)
                val inConstructor =
                    (method.isPrimaryConstructor or not sym.owner.`is`(Module) and not sym.`is`(Mutable) and checkAnonFun(method))
                    and ctx.owner.enclosingClass == sym.owner

                val noField = inConstructor and (sym.`is`(ParamAccessor) or seenPrivateVals.contains(sym))
                # used inside constructor, accessed on this,
                # could use constructor argument instead, no need to retain field
                if not noField: retain()
            case _: retain()

    override def transformIdent(tree: tpd.Ident)(using Context): tpd.Tree =
        markUsedPrivateSymbols(tree)
        tree

    override def transformSelect(tree: tpd.Select)(using Context): tpd.Tree =
        markUsedPrivateSymbols(tree)
        tree

    override def transformValDef(tree: tpd.ValDef)(using Context): tpd.Tree =
        if (mightBeDropped(tree.symbol)): seenPrivateVals += tree.symbol
        tree

    override def checkPostCondition(tree: tpd.Tree)(using Context): Unit =
        """ All initializers for non-lazy fields should be moved into constructor.
            All non-abstract methods should be implemented (this is assured for constructors
            in this phase and for other methods in memoize).
        """
        def emptyRhsOK(sym: Symbol) =
            sym.isOneOf(DeferredOrLazy) or sym.isConstructor and sym.owner.isAllOf(NoInitsTrait)

        match tree:
        case (tree: ValDef) if tree.symbol.exists and tree.symbol.owner.isClass and not tree.symbol.`is`(Lazy) and not tree.symbol.hasAnnotation(defn.ScalaStaticAnnot):
            assert(tree.rhs.isEmpty, i"{tree}: initializer should be moved to constructors")
        case (tree: DefDef) if not emptyRhsOK(tree.symbol):
            assert(not tree.rhs.isEmpty, i"unimplemented: {tree}")
        case _: ()

    private def noDirectRefsFrom(tree: Tree)(using Context) = tree.isDef and tree.symbol.isClass
    """ @return true  if after ExplicitOuter, all references from this tree go via an
                      outer link, so no parameter accessors need to be rewired to parameters
    """

    private def mightBeDropped(sym: Symbol)(using Context) =
        sym.`is`(Private, butNot = MethodOrLazy) and not sym.isAllOf(MutableParamAccessor)
    """ Class members that can be eliminated if referenced only from their own
        constructor.
    """

    private val MutableParamAccessor = Mutable | ParamAccessor

    override def transformTemplate(tree: Template)(using Context): Tree =
        val cls = ctx.owner.asClass
        val DefDef(nme.CONSTRUCTOR, (vparams: List[ValDef] @unchecked) :: Nil, _, EmptyTree) as constr =
            (tree.constr: @unchecked)
        # Produce aligned accessors and constructor parameters. We have to adjust
        # for any outer parameters, which are last in the sequence of original
        # parameter accessors but come first in the constructor parameter list.
        val accessors = cls.paramGetters

        val vparamsWithOuterLast =
            match vparams:
            case vparam :: rest if vparam.name == nme.OUTER: rest ::: vparam :: Nil
            case _: vparams

        val paramSyms = vparamsWithOuterLast `map` (_.symbol)

        # Adjustments performed when moving code into the constructor:
        #  (1) Replace references to param accessors by constructor parameters
        #      except possibly references to mutable variables, if `excluded = Mutable`.
        #      (Mutable parameters should be replaced only during the super call)
        #  (2) If the parameter accessor reference was to an alias getter,
        #      drop the () when replacing by the parameter.
        object intoConstr extends TreeMap:
            private var inSuperCall := False

            override def transform(tree: Tree)(using Context): Tree =
                match tree:
                case Ident(_) | Select(This(_), _):
                    var sym := tree.symbol
                    def isOverridableSelect = tree.isInstanceOf[Select] and not sym.isEffectivelyFinal
                    def switchOutsideSupercall = not sym.isMutableVarOrAccessor and not isOverridableSelect
                    # If true, switch to constructor parameters also in the constructor body
                    # that follows the super call.
                    # Variables need to go through the getter since they might have been updated.
                    # References via this need to use the getter as well as long as that getter
                    # can be overridden. This is needed to handle overrides correctly. See run/i15723.scala.
                    # Note that in a supercall we need to switch to parameters in any case since then
                    # calling the virtual getter call would be illegal.
                    #
                    # Note: We intentionally treat references via this and identifiers differently
                    # here. Identifiers in a constructor always bind to the parameter. This is
                    # done for backwards compatbility.
                    if sym.`is`(ParamAccessor) and (switchOutsideSupercall or inSuperCall):
                        sym := sym.subst(accessors, paramSyms)
                    if sym.maybeOwner.isConstructor: ref(sym).withSpan(tree.span) else: tree
                case Apply(fn, Nil):
                    val fn1 = transform(fn)
                    if ((fn1 `ne` fn) and fn1.symbol.`is`(Param) and fn1.symbol.owner.isPrimaryConstructor): fn1  # in this case, fn1.symbol was an alias for a parameter in a superclass
                    else: cpy.Apply(tree)(fn1, Nil)
                case _: if (noDirectRefsFrom(tree)): tree else: super.transform(tree)

            def apply(tree: Tree, prevOwner: Symbol)(using Context): Tree =
                inSuperCall := isSuperConstrCall(tree)
                transform(tree).changeOwnerAfter(prevOwner, constr.symbol, thisPhase)

        def isRetained(acc: Symbol) = not mightBeDropped(acc) or retainedPrivateVals(acc)
        val constrStats = new mutable.ListBuffer[Tree]
        val clsStats = new mutable.ListBuffer[Tree]

        def mapOuter(outerParam: Symbol) =
            """ Map outer getters $outer and outer accessors $A$B$$$outer to the given outer parameter."""
            new TreeMap:
                override def transform(tree: Tree)(using Context) =
                    match tree:
                    case Apply(fn, Nil) if (fn.symbol.`is`(OuterAccessor) or fn.symbol.isGetter and fn.symbol.name == nme.OUTER) and fn.symbol.info.resultType.classSymbol == outerParam.info.classSymbol:
                        ref(outerParam)
                    case Assign(lhs, rhs) if lhs.symbol.name == nme.OUTER: #[ not transform LHS of assignment to $outer field ]# cpy.Assign(tree)(lhs, super.transform(rhs))
                    case (dd: DefDef) if dd.name.endsWith(nme.OUTER.asSimpleName): #[ not transform RHS of outer accessor ]# dd
                    case (tree: RefTree) if tree.symbol.`is`(ParamAccessor) and tree.symbol.name == nme.OUTER:
                        ref(outerParam)
                    case _: super.transform(tree)

        val dropped = mutable.Set.empty[Symbol]

        # Split class body into statements that go into constructor and
        # definitions that are kept as members of the class.
        def splitStats(stats: List[Tree]): Unit =
            match stats:
            case stat :: stats1:
                match stat:
                case ValDef(name, tpt, _) as stat if not stat.symbol.`is`(Lazy) and not stat.symbol.hasAnnotation(defn.ScalaStaticAnnot):
                    val sym = stat.symbol
                    if (isRetained(sym)):
                        if (not stat.rhs.isEmpty and not isWildcardArg(stat.rhs)):
                            constrStats += Assign(ref(sym), intoConstr(stat.rhs, sym)).withSpan(stat.span)
                        clsStats += cpy.ValDef(stat)(rhs = EmptyTree)
                    else if (not stat.rhs.isEmpty):
                        dropped += sym
                        sym.copySymDenotation(initFlags = sym.flags &~ Private, owner = constr.symbol).installAfter:
                            thisPhase
                        constrStats += intoConstr(stat, sym)
                    else: dropped += sym
                case DefDef(name, _, tpt, _) as stat if stat.symbol.isGetter and not stat.symbol.`is`(Lazy) and not stat.symbol.owner.isInlineTrait:
                    val sym = stat.symbol
                    assert(isRetained(sym), sym)
                    if sym.isConstExprFinalVal:
                        if stat.rhs.isInstanceOf[Literal]: clsStats += stat
                        else:
                            constrStats += intoConstr(stat.rhs, sym)
                            clsStats += cpy.DefDef(stat)(rhs = Literal(sym.constExprFinalValConstantType.value).withSpan(stat.span))
                    else if not sym.owner.`is`(Trait): clsStats += stat
                    else:
                        if not stat.rhs.isEmpty and not isWildcardArg(stat.rhs):
                            #[ !!! Work around #9390
                             * This should really just be `sym.setter`. However, if we do that, we'll miss
                             * setters for mixed in `private var`s. Even though the scope clearly contains the
                             * setter symbol with the correct Name structure (since the `find` finds it),
                             * `.decl(setterName)` used by `.setter` through `.accessorNamed` will *not* find it.
                             * Could it be that the hash table of the `Scope` is corrupted?
                             * We still try `sym.setter` first as an optimization, since it will work for all
                             * public vars in traits and all (public or private) vars in classes.
                            ]#
                            val symSetter =
                                if sym.setter.exists: sym.setter
                                else:
                                    val setterName = sym.asTerm.name.setterName
                                    sym.owner.info.decls.find(d => d.`is`(Accessor) and d.name == setterName)

                            val setter =
                                if (symSetter.exists): symSetter else: sym.accessorNamed(Mixin.traitSetterName(sym.asTerm))

                            constrStats += Apply(ref(setter), intoConstr(stat.rhs, sym).withSpan(stat.span) :: Nil)
                        clsStats += cpy.DefDef(stat)(rhs = EmptyTree)
                case DefDef(nme.CONSTRUCTOR, ((ValDef(nme.OUTER, _, _) as outerParam) :: _) :: Nil, _, _):
                    clsStats += mapOuter(outerParam.symbol).transform(stat)
                case (_: DefTree): clsStats += stat
                case _: constrStats += intoConstr(stat, tree.symbol)
                splitStats(stats1)
            case Nil: ()

        def checkNoFieldClashes() =
            """ Check that we do not have both a private field with name `x` and a private field
                with name `FieldName(x)`. These will map to the same JVM name and therefore cause
                a duplicate field error. If that case arises (as in i13862.scala), use an explicit
                name `x$field` instead of `FieldName(x).
            """
            val fieldNames = mutable.Set.empty[Name]
            for case (field: ValDef) in clsStats:
                match field.symbol.name:
                case FieldName(_): ()
                case name: fieldNames += name
            for case (field: ValDef) in clsStats:
                match field.symbol.name:
                case FieldName(name) as fldName if fieldNames.contains(name):
                    val newName = ExplicitFieldName(name)
                    report.log(i"avoid field/field conflict by renaming {fldName} to {newName}")
                    field.symbol.copySymDenotation(name = newName).installAfter(thisPhase)
                case _: ()

        splitStats(tree.body)
        checkNoFieldClashes()

        # The initializers for the retained accessors */
        val copyParams =
            accessors `flatMap` local:
                acc =>
                    if (not isRetained(acc)):
                        dropped += acc
                        Nil
                    else if (not isRetained(acc.field)):
                        # It may happen for unit fields, tests/run/i6987.scala
                        dropped += acc.field
                        Nil
                    else:
                        val param = acc.subst(accessors, paramSyms)
                        if (param.hasAnnotation(defn.ConstructorOnlyAnnot)):
                            report.error(
                                em"{acc.name} is marked `@constructorOnly` but it is retained as a field in {acc.owner}",
                                acc.srcPos
                            )
                        val target = if (acc.`is`(Method)): acc.field else: acc
                        if (not target.exists): Nil  # this case arises when the parameter accessor is an alias
                        else:
                            val assigns = Assign(ref(target), ref(param)).withSpan(tree.span) :: Nil
                            if (acc.name != nme.OUTER): assigns
                            else:
                                # insert test: if ($outer eq null) throw new NullPointerException
                                val nullTest =
                                    If(
                                        ref(param).select(defn.Object_eq).appliedTo(nullLiteral),
                                        Throw(New(defn.NullPointerExceptionClass.typeRef, Nil)),
                                        unitLiteral
                                    )

                                nullTest :: assigns

        # Drop accessors that are not retained from class scope
        if (dropped.nonEmpty):
            val clsInfo = cls.classInfo
            val decls = clsInfo.decls.filteredScope(not dropped.contains(_))
            val clsInfo2 = clsInfo.derivedClassInfo(decls = decls)
            cls.copySymDenotation(info = clsInfo2).installAfter(thisPhase)
            # TODO: this happens to work only because Constructors is the last phase in group
        val (superCalls, followConstrStats) = splitAtSuper(constrStats.toList)

        val mappedSuperCalls =
            match vparams:
            case (ValDef(nme.OUTER, _, _) as outerParam) :: _:
                superCalls.map(mapOuter(outerParam.symbol).transform)
            case _: superCalls

        # Lazy Vals may decide to create an eager val instead of a lazy val
        # this val should be assigned before constructor body code starts running

        val (lazyAssignments, stats) =
            followConstrStats.partition:
                case Assign(l, r) if l.symbol.name.`is`(NameKinds.LazyLocalName): True
                case _: False
        val finalConstrStats = copyParams ::: mappedSuperCalls ::: lazyAssignments ::: stats

        val expandedConstr =
            if (cls.isAllOf(NoInitsTrait)):
                assert:
                    finalConstrStats.isEmpty or:
                        from dotty.tools.dotc.transform.sjs.JSSymUtils import *
                        ctx.settings.scalajs.value and cls.isJSType
                constr
            else: cpy.DefDef(constr)(rhs = Block(finalConstrStats, unitLiteral))

        cpy.Template(tree)(constr = expandedConstr, body = clsStats.toList)
