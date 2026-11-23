
package dotty.tools
package dotc
package magic

import ast.*
import core.*
import Contexts.Context
import StdNames.{nme, tpnme}
import Trees.*

trait MagicUntypedTreeInfo extends UntypedTreeInfo:
  self: Trees.Instance[Untyped] =>

    import untpd.*

    /** Also recognizes a Magic repeated parameter type `*T` */
    override def isRepeatedParamType(tree: Tree)(using Context): Boolean = stripByNameType(tree) match
        case PrefixOp(Ident(tpnme.raw.STAR), _) => true
        case _ => super.isRepeatedParamType(tree)

    /** Is this argument node of the form * <expr>, or is it a reference to
     *  such an argument ? The latter case can happen when an argument is lifted.
     */
    override def isSpread(tree: Tree)(using Context): Boolean = unbind(tree) match
        case untpd.PrefixOp(Ident(nme.raw.STAR), tree) => true
        case _ => super.isSpread(tree)

    override def refersTo(arg: untpd.Tree, param: untpd.ValDef)(using Context): Boolean = arg match
        case untpd.PrefixOp(Ident(nme.raw.STAR), arg1) => refersTo(arg1, param)
        case _ => super.refersTo(arg, param)