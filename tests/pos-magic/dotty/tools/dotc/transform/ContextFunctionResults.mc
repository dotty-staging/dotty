# package dotty.tools
# package dotc
# package transform
from core import *
from Contexts import *
from Symbols import *
from Types import *
from Annotations import *
from Constants import *
from Phases import *
from Decorators import *
from StdNames import nme
from ast import untpd
from ast.tpd import *
from config import Config

object ContextFunctionResults:
    def annotateContextResults(mdef: DefDef)(using Context): Unit =
        """ Annotate methods that have context function result types directly matched by context
            closures on their right-hand side. Parameters to such closures will be integrated
            as additional method parameters in erasure.

            A @ContextResultCount(n) annotation means that the method's result type
            consists of a string of `n` nested context closures.
        """
        def contextResultCount(rhs: Tree, tp: Type): Int =
            match tp:
            case defn.ContextFunctionType(_, resTpe):
                match rhs:
                case closureDef(meth): 1 + contextResultCount(meth.rhs, resTpe)
                case _: 0
            case _: 0

        val meth = mdef.symbol

        # Disable context result annotations for anonymous functions
        # and for implementations of PolyFunction
        def disabled =
            meth.isAnonymousFunction
            or meth.name == nme.apply and meth.owner.isAnonymousClass and meth.owner.info.parents.exists(_.isRef(defn.PolyFunctionClass))

        val count = contextResultCount(mdef.rhs, mdef.tpt.tpe)
        if Config.flattenContextFunctionResults and count != 0 and not disabled:
            val countAnnot =
                Annotation(defn.ContextResultCountAnnot, Literal(Constant(count)), mdef.symbol.span)

            mdef.symbol.addAnnotation(countAnnot)
    end annotateContextResults

    def contextResultCount(sym: Symbol)(using Context): Int =
        """ The argument of a ContextResultCount annotation, or 0 if none exists.
            See PostTyper#annotateContextResults.
        """
        match sym.getAnnotation(defn.ContextResultCountAnnot):
        case Some(annot):
            val ast.Trees.Literal(Constant(crCount: Int)) :: Nil = (annot.arguments: @unchecked)
            crCount
        case none: 0

    def contextResultsAreErased(sym: Symbol)(using Context): Boolean =
        """ True iff `ContextResultCount` is not zero and all context functions in the result
            type are erased.
        """
        def allErased(tp: Type): Boolean =
            match tp.dealias:
            case defn.FunctionTypeOfMethod(mt: MethodType) as ft if mt.isContextualMethod:
                mt.nonErasedParamCount == 0 and allErased(mt.resType)
            case _: True

        contextResultCount(sym) > 0 and allErased(sym.info.finalResultType)

    def integrateContextResults(tp: Type, crCount: Int)(using Context): Type =
        """ Turn the first `crCount` context function types in the result type of `tp`
            into the curried method types.
        """
        if crCount == 0: tp
        else:
            match tp.dealias:
            case ExprType(rt): integrateContextResults(rt, crCount)
            case (tp: MethodOrPoly):
                tp.derivedLambdaType(resType = integrateContextResults(tp.resType, crCount))
            case defn.FunctionTypeOfMethod(mt) if mt.isContextualMethod:
                mt.derivedLambdaType(resType = integrateContextResults(mt.resType, crCount - 1))

    def totalParamCount(sym: Symbol)(using Context): Int =
        """ The total number of parameters of method `sym`, not counting
            erased parameters, but including context result parameters.
        """
        def contextParamCount(tp: Type, crCount: Int): Int =
            if crCount == 0: 0
            else:
                val defn.ContextFunctionType(params, resTpe) = (tp: @unchecked)
                val rest = contextParamCount(resTpe, crCount - 1)
                val nonErasedParams = params.count(not _.hasAnnotation(defn.ErasedParamAnnot))
                nonErasedParams + rest

        def normalParamCount(tp: Type): Int =
            match tp.widenExpr.stripPoly:
            case MethodType(pnames) as mt: mt.nonErasedParamCount + normalParamCount(mt.resType)
            case _: contextParamCount(tp, contextResultCount(sym))

        normalParamCount(sym.info)
    end totalParamCount

    def contextFunctionResultTypeAfter(meth: Symbol, depth: Int)(using Context) =
        """ The `depth` levels nested context function type in the result type of `meth`"""
        def recur(tp: Type, n: Int): Type =
            if n == 0: tp
            else:
                match tp.dealias:
                case defn.FunctionTypeOfMethod(mt): recur(mt.resType, n - 1)

        recur(meth.info.finalResultType, depth)

    def integrateSelect(tree: untpd.Tree, n: Int = 0)(using Context): Boolean =
        """ Should selection `tree` be eliminated since it refers to an `apply`
            node of a context function type whose parameters will end up being
            integrated in the  preceding method?
            @param `n` the select nodes seen in previous recursive iterations of this method
        """
        if ctx.erasedTypes: atPhase(erasurePhase)(integrateSelect(tree, n))
        else:
            match tree:
            case Select(qual, name):
                if name == nme.apply:
                    match qual.tpe.nn.widenDealias:
                    case defn.FunctionTypeOfMethod(mt) if mt.isContextualMethod: integrateSelect(qual, n + 1)
                    case _: n > 0 and contextResultCount(tree.symbol) >= n
                else: n > 0 and contextResultCount(tree.symbol) >= n
            case Ident(name): n > 0 and contextResultCount(tree.symbol) >= n
            case Apply(fn, args): integrateSelect(fn, n)
            case TypeApply(fn, _): integrateSelect(fn, n)
            case Block(_, expr): integrateSelect(expr, n)
            case Inlined(_, _, expr): integrateSelect(expr, n)
            case _: False
end ContextFunctionResults
