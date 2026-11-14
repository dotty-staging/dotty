# package dotty.tools.dotc
# package transform
from core import *
from Decorators import *
from Flags import *
from Types import *
from Contexts import *
from Symbols import *
from NameKinds import *
import dotty.tools.dotc.ast.tpd
from tpd import *
import scala.collection.mutable
from dotty.tools.dotc.core.Annotations import *
from dotty.tools.dotc.core.Names import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.quoted import *
import scala.annotation.constructorOnly

trait ReifiedReflect:
    """Helper methods to construct trees calling methods in `Quotes.reflect` based on the current `quotes` tree"""
    def quotesTree: Tree
    """Stable reference to the instance of `scala.quoted.Quotes`"""

    def _self_(using Context): Tree = quotesTree.select(defn.Quotes_reflect)

    def TermTpt(using Context) = _self_.select(defn.Quotes_reflect_TermType)
    """Create type for `quotes.reflect.Term`"""

    def TypeTreeTpt(using Context) = _self_.select(defn.Quotes_reflect_TypeTreeType)
    """Create type for `quotes.reflect.TypeTree`"""

    def Apply(fn: Tree, args: List[Tree])(using Context) =
        """Create tree for `quotes.reflect.Apply(<fn>, List(<args>*))`"""
        val argTrees = tpd.mkList(args, TermTpt)
        _self_.select(defn.Quotes_reflect_Apply).select(defn.Quotes_reflect_Apply_apply).appliedTo(
            fn,
            argTrees,
        )

    def TypeApply(fn: Tree, args: List[Tree])(using Context) =
        """Create tree for `quotes.reflect.TypeApply(<fn>, List(<args>*))`"""
        val argTrees = tpd.mkList(args, TypeTreeTpt)
        _self_.select(defn.Quotes_reflect_TypeApply).select(defn.Quotes_reflect_TypeApply_apply).appliedTo(
            fn,
            argTrees,
        )

    def Assign(lhs: Tree, rhs: Tree)(using Context) =
        _self_.select(defn.Quotes_reflect_Assign).select(defn.Quotes_reflect_Assign_apply).appliedTo(
            lhs,
            rhs,
        )
    """Create tree for `quotes.reflect.Assign(<lhs>, <rhs>)`"""

    def Inferred(typeTree: Tree)(using Context) =
        _self_.select(defn.Quotes_reflect_Inferred).select(defn.Quotes_reflect_Inferred_apply).appliedTo:
            typeTree
    """Create tree for `quotes.reflect.Inferred(<typeTree>)`"""

    def Literal(constant: Tree)(using Context) =
        _self_.select(defn.Quotes_reflect_Literal).select(defn.Quotes_reflect_Literal_apply).appliedTo:
            constant
    """Create tree for `quotes.reflect.Literal(<constant>)`"""

    def TypeReprOf(tpe: Type)(using Context) =
        _self_.select(defn.Quotes_reflect_TypeRepr).select(defn.Quotes_reflect_TypeRepr_of).appliedToType(tpe).appliedTo:
            tpd.Quote(TypeTree(tpe), Nil).select(nme.apply).appliedTo(quotesTree)
    """Create tree for `quotes.reflect.TypeRepr.of(Type.of[<tpe>](quotes))`"""

    def TypeRepr_typeConstructorOf(classTree: Tree)(using Context) =
        _self_.select(defn.Quotes_reflect_TypeRepr).select(defn.Quotes_reflect_TypeRepr_typeConstructorOf).appliedTo:
            classTree
    """Create tree for `quotes.reflect.TypeRepr.typeConstructorOf(<classTree>)`"""

    def asTerm(expr: Tree)(using Context) = _self_.select(defn.Quotes_reflect_asTerm).appliedTo(expr)
    """Create tree for `quotes.reflect.asTerm(<expr>)`"""

    def asType(tpe: Type)(typeRepr: Tree)(using Context) =
        _self_.select(defn.Quotes_reflect_TypeReprMethods).select(defn.Quotes_reflect_TypeReprMethods_asType).appliedTo(typeRepr).asInstance:
            defn.QuotedTypeClass.typeRef.appliedTo(tpe)
    """Create tree for `quotes.reflect.TypeReprMethods.asType(<typeRepr>)`"""

    def asExpr(tpe: Type)(term: Tree)(using Context) =
        _self_.select(defn.Quotes_reflect_TreeMethods).select(defn.Quotes_reflect_TreeMethods_asExpr).appliedTo(term).asInstance:
            defn.QuotedExprClass.typeRef.appliedTo(tpe)
    """Create tree for `quotes.reflect.TreeMethods.asExpr(<term>).asInstanceOf[<tpe>]`"""
end ReifiedReflect
