# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.ContextOps import *
from .dotty.tools.dotc.typer import Docstrings

open class CookComments extends MegaPhase.MiniPhase:
    override open def phaseName: String = CookComments.name
    override open def description: String = CookComments.description

    override open def transformTypeDef(tree: tpd.TypeDef)(using Context): tpd.Tree =
        if (ctx.settings.XcookComments.value and tree.isClassDef):
            cls = tree.symbol
            cookingCtx = ctx.localContext(tree, cls).setNewScope
            template = tree.rhs.asInstanceOf[tpd.Template]
            owner = template._self_.symbol.orElse(cls)
            template.body.foreach(stat => Docstrings.cookComment(stat.symbol, owner)(using cookingCtx))
            Docstrings.cookComment(cls, cls)(using cookingCtx)
        tree

object CookComments:
    val name = "cookComments"
    val description: String = "cook the comments: expand variables, doc, etc."
