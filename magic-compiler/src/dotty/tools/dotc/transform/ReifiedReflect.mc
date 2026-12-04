# package dotty.tools.dotc
# package transform
from .core import *
from .Decorators import *
from .Flags import *
from .Types import *
from .Contexts import *
from .Symbols import *
from .NameKinds import *
from .dotty.tools.dotc.ast import tpd
from .tpd import *
from scala.collection import mutable
from .dotty.tools.dotc.core.Annotations import *
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.quoted import *
from scala.annotation import constructorOnly

trait ReifiedReflect:
    """ Helper methods to construct trees calling methods in `Quotes.reflect` based on the current `quotes` tree"""
    def quotesTree: Tree
    """ Stable reference to the instance of `scala.quoted.Quotes`"""

    open def _self_(using Context): Tree = quotesTree.select(defn.Quotes_reflect)

    open def TermTpt(using Context) =
        """ Create type for `quotes.reflect.Term`"""
        _self_.select(defn.Quotes_reflect_TermType)

    open def TypeTreeTpt(using Context) =
        """ Create type for `quotes.reflect.TypeTree`"""
        _self_.select(defn.Quotes_reflect_TypeTreeType)

    open def Apply(fn: Tree, args: List[Tree])(using Context) =
        """ Create tree for `quotes.reflect.Apply(<fn>, List(<args>*))`"""
        argTrees = tpd.mkList(args, TermTpt)
        _self_.select(defn.Quotes_reflect_Apply).select(defn.Quotes_reflect_Apply_apply).appliedTo(
            fn,
            argTrees
        )

    open def TypeApply(fn: Tree, args: List[Tree])(using Context) =
        """ Create tree for `quotes.reflect.TypeApply(<fn>, List(<args>*))`"""
        argTrees = tpd.mkList(args, TypeTreeTpt)
        _self_.select(defn.Quotes_reflect_TypeApply).select(defn.Quotes_reflect_TypeApply_apply).appliedTo(
            fn,
            argTrees
        )

    open def Assign(lhs: Tree, rhs: Tree)(using Context) =
        """ Create tree for `quotes.reflect.Assign(<lhs>, <rhs>)`"""
        _self_.select(defn.Quotes_reflect_Assign).select(defn.Quotes_reflect_Assign_apply).appliedTo(
            lhs,
            rhs
        )

    open def Inferred(typeTree: Tree)(using Context) =
        """ Create tree for `quotes.reflect.Inferred(<typeTree>)`"""
        _self_.select(defn.Quotes_reflect_Inferred).select(defn.Quotes_reflect_Inferred_apply).appliedTo:
            typeTree

    open def Literal(constant: Tree)(using Context) =
        """ Create tree for `quotes.reflect.Literal(<constant>)`"""
        _self_.select(defn.Quotes_reflect_Literal).select(defn.Quotes_reflect_Literal_apply).appliedTo:
            constant

    open def TypeReprOf(tpe: Type)(using Context) =
        """ Create tree for `quotes.reflect.TypeRepr.of(Type.of[<tpe>](quotes))`"""
        _self_.select(defn.Quotes_reflect_TypeRepr).select(defn.Quotes_reflect_TypeRepr_of).appliedToType(tpe).appliedTo:
            tpd.Quote(TypeTree(tpe), Nil).select(nme.apply).appliedTo(quotesTree)

    open def TypeRepr_typeConstructorOf(classTree: Tree)(using Context) =
        """ Create tree for `quotes.reflect.TypeRepr.typeConstructorOf(<classTree>)`"""
        _self_.select(defn.Quotes_reflect_TypeRepr).select(defn.Quotes_reflect_TypeRepr_typeConstructorOf).appliedTo:
            classTree

    open def asTerm(expr: Tree)(using Context) =
        """ Create tree for `quotes.reflect.asTerm(<expr>)`"""
        _self_.select(defn.Quotes_reflect_asTerm).appliedTo(expr)

    open def asType(tpe: Type)(typeRepr: Tree)(using Context) =
        """ Create tree for `quotes.reflect.TypeReprMethods.asType(<typeRepr>)`"""
        _self_.select(defn.Quotes_reflect_TypeReprMethods).select(defn.Quotes_reflect_TypeReprMethods_asType).appliedTo(typeRepr).asInstance:
            defn.QuotedTypeClass.typeRef.appliedTo(tpe)

    open def asExpr(tpe: Type)(term: Tree)(using Context) =
        """ Create tree for `quotes.reflect.TreeMethods.asExpr(<term>).asInstanceOf[<tpe>]`"""
        _self_.select(defn.Quotes_reflect_TreeMethods).select(defn.Quotes_reflect_TreeMethods_asExpr).appliedTo(term).asInstance:
            defn.QuotedExprClass.typeRef.appliedTo(tpe)
end ReifiedReflect
