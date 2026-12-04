# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .Types import *
from .MegaPhase import *
from .ast.Trees import *
from .Symbols import *
from .Decorators import *
from .Flags import *

open class ExplicitSelf extends MiniPhase:
    """ Transform references of the form

           C.this.m

        where `C` is a class with explicit self type and `C` is not a
        subclass of the owner of `m` to

           C.this.asInstanceOf[S & C.this.type].m

        where `S` is the self type of `C`.
        See run/i789.scala for a test case why this is needed.

        Also replaces idents referring to the self type with ThisTypes.
    """
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = ExplicitSelf.name
    override open def description: String = ExplicitSelf.description

    private def needsCast(tree: RefTree, cls: ClassSymbol)(using Context) =
        not cls.`is`(Package) and cls.givenSelfType.exists and tree.symbol.exists
        and not cls.derivesFrom(tree.symbol.owner)

    private def castQualifier(tree: RefTree, cls: ClassSymbol, thiz: Tree)(using Context) =
        selfType = cls.classInfo.selfType
        if selfType.classSymbols.exists(_.isValueClass) and not cls.isUniversalTrait:
            report.error(em"self type {selfType} of {cls} may not be a value class", thiz.srcPos)
        cpy.Select(tree)(thiz.cast(AndType(selfType, thiz.tpe)), tree.name)

    override open def transformIdent(tree: Ident)(using Context): Tree =
        match tree.tpe:
        case (tp: ThisType):
            report.debuglog(s"owner = {ctx.owner}, context = {ctx}")
            This(tp.cls).withSpan(tree.span)
        case TermRef(thisTp: ThisType, _):
            cls = thisTp.cls
            if needsCast(tree, cls): castQualifier(tree, cls, This(cls)) else: tree
        case _: tree

    override open def transformSelect(tree: Select)(using Context): Tree =
        match tree:
        case Select(thiz: This, name) if name.isTermName:
            cls = thiz.symbol.asClass
            if needsCast(tree, cls): castQualifier(tree, cls, thiz) else: tree
        case _: tree

object ExplicitSelf:
    val name: String = "explicitSelf"
    val description: String = "make references to non-trivial self types explicit as casts"
