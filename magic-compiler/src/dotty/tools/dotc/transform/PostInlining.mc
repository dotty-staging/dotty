# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .DenotTransformers import IdentityDenotTransformer
from .SyntheticMembers import *
from .ast.tpd import *

open class PostInlining extends MacroTransform, IdentityDenotTransformer:
    """ A phase that adds mirror support for anonymous mirrors created at inlining."""
    private val thisPhase: {self} = self
    override open def phaseName: String = PostInlining.name
    override open def description: String = PostInlining.description
    override open def changesMembers = True

    override #[protected]# open def run(using Context): Unit =
        if ctx.compilationUnit.needsMirrorSupport: super.run

    open lazy val synthMbr: SyntheticMembers = new SyntheticMembers(thisPhase)

    open def newTransformer(using Context): Transformer =
        new Transformer:
            override def transform(tree: Tree)(using Context): Tree =
                match super.transform(tree):
                case (tree1: Template) if tree1.hasAttachment(ExtendsSingletonMirror) or tree1.hasAttachment(ExtendsSumOrProductMirror):
                    synthMbr.addMirrorSupport(tree1)
                case tree1: tree1

object PostInlining:
    val name: String = "postInlining"
    val description: String = "add mirror support for inlined code"
