# package dotty.tools.dotc
# package transform
from .MegaPhase import *
from .core.DenotTransformers import *
from .core.Symbols import *
from .core.Contexts import *
from .ast import TreeTypeMap
from .core.Types import *
from .core.Flags import *
from .core.Decorators import *
from .collection import mutable
from .ast.Trees import *
from .core.NameKinds import SuperArgName
from .config import Feature
from .core.Decorators import *

object HoistSuperArgs:
    val name: String = "hoistSuperArgs"
    val description: String = "hoist complex arguments of supercalls to enclosing scope"

open class HoistSuperArgs extends MiniPhase, IdentityDenotTransformer:
    """ This phase hoists complex arguments of supercalls and this-calls out of the enclosing class.
        Example:

        ```
            class B(y: Int) extends A({ def f(x: Int) = x * x; f(y)})
        ```

        is translated to

        ```
            class B(y: Int) extends A(B#B$superArg$1(this.y)) {
              private <static> def B$superArg$1(y: Int): Int = {
                def f(x: Int): Int = x.*(x); f(y)
              }
            }
        ```

        An argument is complex if it contains a method or template definition, a this or a new,
        or it contains an identifier which needs a `this` prefix to be accessed. This is the case
        if the identifier has neither a global reference nor a reference to a parameter of the enclosing class.
        @see needsHoist for an implementation.

        A hoisted argument definition gets the parameters of the class it is hoisted from
        as method parameters. The definition is installed in the scope enclosing the class,
        or, if that is a package, it is made a static method of the class itself.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = HoistSuperArgs.name
    override open def description: String = HoistSuperArgs.description
    override open def runsAfter: Set[String] = Set(ElimByName.name)

    # By name closures need to be introduced first in order to be hoisted out here.

    open class Hoister(cls: Symbol)(using Context):
        """ Defines methods for hoisting complex supercall arguments out of
            parent super calls and constructor definitions.
            Hoisted superarg methods are collected in `superArgDefs`
        """
        open val superArgDefs: mutable.ListBuffer[DefDef] = new mutable.ListBuffer

        private def hoistSuperArg(arg: Tree, cdef: DefDef, lifted: List[Symbol]): Tree =
            """ If argument is complex, hoist it out into its own method and refer to the
                method instead.
                @param   arg    The argument that might be hoisted
                @param   cdef   The definition of the constructor from which the call is made
                @param   lifted Argument definitions that were lifted out in a call prefix
                @return  The argument after possible hoisting
            """
            constr = cdef.symbol

            lazy val origParams =
                #[ The parameters that can be accessed in the supercall ]# if (constr == cls.primaryConstructor):
                    cls.info.decls.filter(d => d.`is`(TypeParam) or d.`is`(ParamAccessor) and not d.isSetter)
                else: allParamSyms(cdef)

            def allParamRefs(tp: Type): List[ParamRef] =
                """ The parameter references defined by the constructor info"""
                match tp:
                case (tp: LambdaType): tp.paramRefs ++ allParamRefs(tp.resultType)
                case _: Nil

            def replaceResult(tp: Type, restpe: Type): Type =
                """ Splice `restpe` in final result type position of `tp`"""
                match tp:
                case (tp: LambdaType): tp.derivedLambdaType(resType = replaceResult(tp.resultType, restpe))
                case _: restpe

            def newSuperArgMethod(argType: Type) =
                """ A method representing a hoisted supercall argument"""
                val (staticFlag, methOwner) =
                    if (cls.owner.`is`(Package)): (JavaStatic, cls) else: (EmptyFlags, cls.owner)
                argTypeWrtConstr = argType.widenTermRefExpr.subst(origParams, allParamRefs(constr.info))

                # argType with references to paramRefs of the primary constructor instead of
                # local parameter accessors
                abstractedArgType =
                    if lifted.isEmpty: argTypeWrtConstr else: MethodType.fromSymbols(lifted, argTypeWrtConstr)

                newSymbol(owner = methOwner, name = SuperArgName.fresh(cls.name.toTermName), flags = Synthetic | Private | Method | staticFlag, info = replaceResult(constr.info, abstractedArgType), coord = constr.coord).enteredAfter:
                    thisPhase

            def refNeedsHoist(tp: Type): Boolean =
                """ Type of a reference implies that it needs to be hoisted"""
                match tp:
                case (tp: ThisType): not tp.cls.isStaticOwner and not cls.isContainedIn(tp.cls)
                case (tp: TermRef): refNeedsHoist(tp.prefix)
                case _: False

            def needsHoist(tree: Tree) =
                """ Super call argument is complex, needs to be hoisted"""
                match tree:
                case (_: DefDef): True
                case (_: Template): True
                case (_: New): not tree.tpe.typeSymbol.isStatic
                case (_: RefTree) | (_: This): refNeedsHoist(tree.tpe)
                case _: False

            def needsRewire(tp: Type) =
                """ Only rewire types that are owned by the current Hoister and is an param or accessor"""
                match tp:
                case (ntp: NamedType):
                    owner = ntp.symbol.maybeOwner
                    (owner == cls or owner == constr) and ntp.symbol.isParamOrAccessor or lifted.contains(ntp.symbol)
                case _: False

            # begin hoistSuperArg
            match arg:
            case _ if arg.existsSubTree(needsHoist):
                superMeth = newSuperArgMethod(arg.tpe)

                var superArgDef :=
                    DefDef(superMeth, prefss =>
                        paramSyms = prefss.flatten.map(pref => if pref.isType: pref.tpe.typeSymbol else: pref.symbol)

                        tmap =
                            new TreeTypeMap(
                                typeMap = new TypeMap:
                                    lazy val origToParam = (origParams ::: lifted).zip(paramSyms).toMap

                                    def apply(tp: Type) =
                                        match tp:
                                        case (tp: NamedType) if needsRewire(tp):
                                            match origToParam.get(tp.symbol):
                                            case Some(mappedSym): if (tp.symbol.isType): mappedSym.typeRef else: mappedSym.termRef
                                            case `None`: mapOver(tp)
                                        case _: mapOver(tp)
                                , treeMap = local:
                                    case (tree: RefTree) if needsRewire(tree.tpe): cpy.Ident(tree)(tree.name).withType(tree.tpe)
                                    case tree: tree
                            )

                        tmap(arg).changeOwnerAfter(constr, superMeth, thisPhase)
                    )

                if Feature.ccEnabled:
                    superArgDef := cpy.DefDef(superArgDef)(tpt = cpy.TypeTree(superArgDef.tpt)(inferred = True))
                superArgDefs += superArgDef

                def termParamRefs(tp: Type, params: List[Symbol]): List[List[Tree]] =
                    match tp:
                    case (tp: PolyType): termParamRefs(tp.resultType, params)
                    case (tp: MethodType):
                        val (thisParams, otherParams) = params.splitAt(tp.paramNames.length)
                        thisParams.map(ref) :: termParamRefs(tp.resultType, otherParams)
                    case _: Nil

                val (typeParams, termParams) = origParams.span(_.isType)

                var res :=
                    ref(superMeth).appliedToTypes(typeParams.map(_.typeRef)).appliedToArgss:
                        termParamRefs(constr.info, termParams)

                if lifted.nonEmpty: res := res.appliedToArgs(lifted.map(ref))
                report.log(i"hoist {arg}, cls = {cls} = {res}")
                res
            case _: arg

        open def hoistSuperArgsFromCall(superCall: Tree, cdef: DefDef, lifted: mutable.ListBuffer[Symbol]): Tree =
            """ Hoist complex arguments in super call out of the class."""
            match superCall:
            case Block(defs, expr) if not expr.symbol.owner.`is`(Scala2x):
                # MO: The guard avoids the crash for #16351.
                # It would be good to dig deeper, but I won't have the time myself to do it.
                cpy.Block(superCall)(
                    stats =
                        defs.mapconserve:
                            case (vdef: ValDef):
                                try: cpy.ValDef(vdef)(rhs = hoistSuperArg(vdef.rhs, cdef, lifted.toList))
                                finally: lifted += vdef.symbol
                            case (ddef: DefDef):
                                try: cpy.DefDef(ddef)(rhs = hoistSuperArg(ddef.rhs, cdef, lifted.toList))
                                finally: lifted += ddef.symbol
                            case stat: stat
                    , expr = hoistSuperArgsFromCall(expr, cdef, lifted)
                )
            case Apply(fn, args):
                cpy.Apply(superCall)(
                    hoistSuperArgsFromCall(fn, cdef, lifted),
                    args.mapconserve(hoistSuperArg(_, cdef, lifted.toList))
                )
            case _: superCall

        open def hoistSuperArgsFromConstr(stat: Tree): Tree =
            """ Hoist complex arguments in this-constructor call of secondary constructor out of the class."""
            match stat:
            case (constr: DefDef) if constr.symbol.isClassConstructor:
                lifted = new mutable.ListBuffer[Symbol]
                cpy.DefDef(constr)(rhs = match constr.rhs:
                    case Block((superCall :: stats1) as stats, expr: Literal):
                        cpy.Block(constr.rhs)(
                            stats.derivedCons(hoistSuperArgsFromCall(superCall, constr, lifted), stats1),
                            expr
                        )
                    case _: hoistSuperArgsFromCall(constr.rhs, constr, lifted)
                )
            case _: stat

    override open def transformTypeDef(tdef: TypeDef)(using Context): Tree =
        match tdef.rhs:
        case Template(cdef, superCall :: others, _, _) as impl:
            hoist = new Hoister(tdef.symbol)
            hoistedSuperCall = hoist.hoistSuperArgsFromCall(superCall, cdef, new mutable.ListBuffer)
            hoistedBody = impl.body.mapconserve(hoist.hoistSuperArgsFromConstr)
            if (hoist.superArgDefs.isEmpty): tdef
            else:
                val (staticSuperArgDefs, enclSuperArgDefs) =
                    hoist.superArgDefs.toList.partition(_.symbol.`is`(JavaStatic))
                flatTree:
                    cpy.TypeDef(tdef)(rhs = cpy.Template(impl)(parents = hoistedSuperCall :: others, body = hoistedBody ++ staticSuperArgDefs)) :: enclSuperArgDefs
        case _: tdef
