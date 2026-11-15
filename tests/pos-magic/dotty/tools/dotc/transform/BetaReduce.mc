# package dotty.tools
# package dotc
# package transform
from core import *
from Flags import *
from MegaPhase import *
from Symbols import *
from Contexts import *
from Types import *
from Decorators import *
from StdNames import nme
from ast import TreeTypeMap
from Constants import Constant
from scala.collection.mutable import ListBuffer

class BetaReduce extends MiniPhase:
    """ Rewrite an application

          (([X1, ..., Xm] => (x1, ..., xn) => b): T)[T1, ..., Tm](y1, ..., yn)

        where

          - all yi are pure references without a prefix
          - the closure can also be contextual or erased, but cannot be a SAM type
          - the type parameters Xi and type arguments Ti are optional
          - the type ascription ...: T is optional

        to

          [xi := yi]b

        This is more limited than beta reduction in inlining since it only works for simple variables `yi`.
        It is more general since it also works for type-ascripted closures.

        A typical use case is eliminating redundant closures for blackbox macros that
        return context functions. See i6375.scala.
    """
    from ast.tpd import *
    override def phaseName: String = BetaReduce.name
    override def description: String = BetaReduce.description

    override def transformApply(app: Apply)(using Context): Tree =
        val app1 = BetaReduce(app)
        if app1 `ne` app: report.log(i"beta reduce {app} -> {app1}")
        app1

    override def transformTypeApply(app: TypeApply)(using Context): Tree =
        val app1 = BetaReduce(app)
        if app1 `ne` app: report.log(i"beta reduce {app} -> {app1}")
        app1

object BetaReduce:
    from ast.tpd import *
    val name: String = "betaReduce"
    val description: String = "reduce closure applications"

    def apply(tree: Tree)(using Context): Tree =
        """ Rewrite an application

              ((x1, ..., xn) => b)(e1, ..., en)

            to

              val/def x1 = e1; ...; val/def xn = en; b

            where `def` is used for call-by-name parameters. However, we shortcut any NoPrefix
            refs among the ei's directly without creating an intermediate binding.

            Similarly, rewrites type applications

              ([X1, ..., Xm] => b).apply[T1, .., Tm]

            to

              type X1 = T1; ...; type Xm = Tm; b

            This beta-reduction preserves the integrity of `Inlined` tree nodes.
        """
        val bindingsBuf = new ListBuffer[DefTree]

        def recur(fn: Tree, args: List[Tree]): Option[Tree] =
            match fn:
            case Block((ddef: DefDef) :: Nil, closure: Closure) if ddef.symbol == closure.meth.symbol:
                reduceApplication(ddef, args :: Nil, bindingsBuf)
            case Block((TypeDef(_, template: Template)) :: Nil, Typed(Apply(Select(New(_), _), _), _)) if template.constr.rhs.isEmpty:
                match template.body:
                case (ddef: DefDef) :: Nil: reduceApplication(ddef, args :: Nil, bindingsBuf)
                case _: `None`
            case Block(stats, expr) if stats.forall(isPureBinding):
                recur(expr, args).map(cpy.Block(fn)(stats, _))
            case Inlined(call, bindings, expr) as fn if bindings.forall(isPureBinding):
                recur(expr, args).map(cpy.Inlined(fn)(call, bindings, _))
            case Typed(expr, tpt): recur(expr, args)
            case TypeApply(Select(expr, nme.asInstanceOfPM), List(tpt)): recur(expr, args)
            case _: `None`

        def reduce(fn: Tree, args: List[Tree]): Tree =
            match recur(fn, args):
            case Some(reduced): seq(bindingsBuf.result(), reduced.ensureConforms(tree.tpe)).withSpan(tree.span)
            case `None`: tree

        match tree:
        case Apply(Select(fn, nme.apply), args) if defn.isFunctionNType(fn.tpe): reduce(fn, args)
        case TypeApply(Select(fn, nme.apply), targs) if fn.tpe.typeSymbol `eq` defn.PolyFunctionClass:
            reduce(fn, targs)
        case _: tree

    def reduceApplication(ddef: DefDef, argss: List[List[Tree]], bindings: ListBuffer[DefTree])(using Context): Option[Tree] =
        """ Beta-reduces a call to `ddef` with arguments `args` and registers new bindings.
            @return optionally, the expanded call, or none if the actual argument
                    lists do not match in shape the formal parameters
        """
        val (targs, args) = argss.flatten.partition(_.isType)
        val tparams = ddef.leadingTypeParams
        val vparams = ddef.termParamss.flatten

        def shapeMatch(paramss: List[ParamClause], argss: List[List[Tree]]): Boolean =
            match (paramss, argss):
            case (params :: paramss1, args :: argss1) if params.length == args.length:
                shapeMatch(paramss1, argss1)
            case (Nil, Nil): True
            case _: False

        val targSyms =
            targs.zip(tparams).traverse:
                case (targ, tparam):
                    yield:
                        match targ.tpe.dealias:
                        case TypeRef(NoPrefix, _) as ref: ref.symbol
                        case _:
                            val binding =
                                TypeDef(newSymbol(ctx.owner, tparam.name, EmptyFlags, TypeAlias(targ.tpe), coord = targ.span)).withSpan:
                                    targ.span

                            bindings += binding
                            binding.symbol

        val argSyms =
            args.zip(vparams).traverse:
                case (arg, param):
                    yield:
                        match arg.tpe.dealias:
                        case TermRef(NoPrefix, _) as ref if isPurePath(arg): ref.symbol
                        case _:
                            val isByNameArg = param.tpt.tpe.isInstanceOf[ExprType]

                            val flags =
                                if isByNameArg: Synthetic | Method | (param.symbol.flags & Erased)
                                else: Synthetic | (param.symbol.flags & Erased)

                            val tpe0 =
                                if arg.tpe.isBottomType: param.tpe.widenTermRefExpr
                                else if arg.tpe.dealias.isInstanceOf[ConstantType]: arg.tpe.dealias
                                else: arg.tpe.widen

                            val tpe = if isByNameArg: ExprType(tpe0) else: tpe0
                            val bindingSymbol = newSymbol(ctx.owner, param.name, flags, tpe, coord = arg.span)
                            val binding = if isByNameArg: DefDef(bindingSymbol, arg) else: ValDef(bindingSymbol, arg)
                            if isByNameArg or not ((tpe.isInstanceOf[ConstantType] or tpe.derivesFrom(defn.UnitClass)) and isPureExpr(arg)):
                                bindings += binding.withSpan(arg.span)
                            bindingSymbol

        if shapeMatch(ddef.paramss, argss):
            # We can't assume arguments always match. It's possible to construct a
            # function with wrong apply method by hand which causes `shapeMatch` to fail.
            # See neg/i21952.scala
            val expansion =
                TreeTypeMap(oldOwners = ddef.symbol :: Nil, newOwners = ctx.owner :: Nil, substFrom = (tparams ::: vparams).map(_.symbol), substTo = targSyms ::: argSyms).transform:
                    ddef.rhs

            val expansion1 =
                new TreeMap:
                    override def transform(tree: Tree)(using Context) =
                        match tree.tpe.widenTermRefExpr:
                        case ConstantType(const) if isPureExpr(tree): cpy.Literal(tree)(const)
                        case (tpe: TypeRef) if tree.isTerm and tpe.derivesFrom(defn.UnitClass) and isPureExpr(tree):
                            cpy.Literal(tree)(Constant(()))
                        case _: super.transform(tree)
                .transform(expansion)

            Some(expansion1)
        else: `None`
    end reduceApplication
end BetaReduce
