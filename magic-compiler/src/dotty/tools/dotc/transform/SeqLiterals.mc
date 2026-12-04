# package dotty.tools.dotc
# package transform
from .core import *
from .dotty.tools.dotc.transform.MegaPhase import *
from .Contexts import *

open class SeqLiterals extends MiniPhase:
    """ A transformer that eliminates SeqLiteral's, transforming `SeqLiteral(elems)` to an operation
        equivalent to

            JavaSeqLiteral(elems).toSeq

        Instead of `toSeq`, which takes an implicit, the appropriate "wrapArray" method
        is called directly. The reason for this step is that JavaSeqLiterals, being arrays
        keep a precise type after erasure, whereas SeqLiterals only get the erased type `Seq`,
    """
    from .ast.tpd import *
    override open def phaseName: String = SeqLiterals.name
    override open def description: String = SeqLiterals.description
    override open def runsAfter: Set[String] = Set(PatternMatcher.name)

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case (tpd: SeqLiteral): assert(tpd.isInstanceOf[JavaSeqLiteral])
        case _: ()

    override open def transformSeqLiteral(tree: SeqLiteral)(using Context): Tree =
        match tree:
        case (tree: JavaSeqLiteral): tree
        case _:
            arr = JavaSeqLiteral(tree.elems, tree.elemtpt)
            #println(i"trans seq $tree, arr = $arr: ${arr.tpe} ${arr.tpe.elemType}")
            elemtp = tree.elemtpt.tpe
            wrapArray(arr, elemtp).withSpan(tree.span).ensureConforms(tree.tpe)

object SeqLiterals:
    val name: String = "seqLiterals"
    val description: String = "express vararg arguments as arrays"
