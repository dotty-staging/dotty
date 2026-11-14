# package dotty.tools.dotc.transform
import scala.annotation.tailrec
from dotty.tools.dotc.ast.tpd import *
import dotty.tools.dotc.core.Contexts.Context
from dotty.tools.dotc.core.Flags import Inline, Synchronized
import dotty.tools.dotc.core.StdNames.nme
from dotty.tools.dotc.core.Symbols import *
import dotty.tools.dotc.transform.MegaPhase.MiniPhase

class SimplifySynchronized extends MiniPhase:
    override def phaseName: String = SimplifySynchronized.name
    override def description: String = SimplifySynchronized.description

    # Turn non-inline methods whose body is contained within a `this.synchronized` call into synchronized methods
    # Besides being more efficient, this also allows tail recursion in such methods.
    override def transformDefDef(tree: DefDef)(using Context): Tree =
        @tailrec def extractSynchronized(rhs: Tree): Option[Tree] =
            match rhs:
            case Apply(TypeApply(Ident(nme.synchronized_), _), synchronizedBody :: Nil): Some(synchronizedBody)
            # `This(X)` means `this` inside `X` but `X.this` inside a nested class of `X`!
            case Apply(TypeApply(Select(t: This, nme.synchronized_), _), synchronizedBody :: Nil) if t.tpe == tree.symbol.owner.thisType:
                Some(synchronizedBody)
            case Block(Nil, expr): extractSynchronized(expr)
            case _: `None`

        if canBeSynchronized(tree.symbol):
            match extractSynchronized(tree.rhs):
            case Some(newRhs):
                tree.symbol.denot.setFlag(Synchronized)
                cpy.DefDef(tree)(rhs = newRhs)
            case `None`: tree
        else: tree

    # However, this is only feasible for methods that are not inline
    private def canBeSynchronized(sym: Symbol)(using Context) =
        not sym.`is`(Inline) and:
            match sym.owner:
            case (cs: ClassSymbol): not cs.parentSyms.contains(defn.AnyValClass)
            case _: False

object SimplifySynchronized:
    val name: String = "simplifySynchronized"
    val description: String = "simplify synchronized blocks when they surround a method body"
