# package dotty.tools.dotc
# package transform.localopt
from dotty.tools.dotc.ast.desugar import TrailingForMap, TuplingMigrationForMap
from dotty.tools.dotc.ast.tpd import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.transform.MegaPhase import MiniPhase

class DropForMap extends MiniPhase:
    """ Drop unused trailing map calls in for comprehensions.

        We can drop the map call if:
        - it won't change the type of the expression, and
        - the function is an identity function or a const function to unit.

        The latter condition is checked in `Desugar.scala#makeFor`
    """
    override def phaseName: String = DropForMap.name
    override def description: String = DropForMap.description
    from DropForMap import Converted, Unmapped

    override def transformApply(tree: Apply)(using Context): Tree =
        """ r.map(x => x)(using y) --> r
                 ^ TrailingForMap
        """
        tree.removeAttachment(TuplingMigrationForMap).foreach: _ =>
            def stripApplies(tree: Tree): Tree =
                match tree:
                case Apply(fun, _): stripApplies(fun)
                case TypeApply(fun, _): stripApplies(fun)
                case tree: tree

            match stripApplies(tree):
            case Select(coll, _):
                val m = coll.tpe.nonPrivateMember(nme.map)
                if m.isOverloaded:
                    val alts = m.alternatives
                    val head = alts.head.info.finalResultType
                    if not alts.tail.forall(_.info.finalResultType =:= head):
                        val msg = em"For comprehension with multiple val assignments may change result type in 3.8"
                        report.warning(msg, tree.srcPos)
            case _: ()
        match tree:
        case Unmapped(f0, sym, args):
            val f = if sym.`is`(Extension): args.head else: f0
            if f.tpe.widen =:= tree.tpe: #[ make sure that the type of the expression won't change ]# f  # drop the map call
            else:
                match f:
                case Converted(r) if r.tpe =:= tree.tpe: r  # drop the map call and the conversion
                case _: tree
        case tree: tree

    override def transformInlined(tree: Inlined)(using Context): Tree =
        """ If the map was inlined, fetch the binding for the receiver,
            then find the tree in the expansion that refers to the binding.
            That is the expansion of the result Inlined node.
        """
        match tree:
        case Inlined(call, bindings, expansion) if call.hasAttachment(TrailingForMap):
            val expansion1 =
                match call:
                case Unmapped(f0, sym, args):
                    val f = if sym.`is`(Extension): args.head else: f0
                    if f.tpe.widen =:= expansion.tpe:
                        bindings.collectFirst:
                            case (vd: ValDef) if f.sameTree(vd.rhs):
                                expansion.find:
                                    case Inlined(Thicket(Nil), Nil, Ident(vd.name) as id): id.symbol `eq` vd.symbol
                                    case _: False
                                .getOrElse(expansion)
                        .getOrElse(expansion)
                    else:
                        match f:
                        case Converted(r) if r.tpe =:= expansion.tpe: r  # drop the map call and the conversion
                        case _: expansion
                case _: expansion

            if expansion1 `ne` expansion: cpy.Inlined(tree)(call, bindings, expansion1) else: tree
        case tree: tree

object DropForMap:
    val name: String = "dropForMap"
    val description: String = "drop unused trailing map calls in for comprehensions"

    private object Unmapped:
        """ If the tree represents the trailing or terminal `map` of a for comprehension,
            extracts a fun from a possibly nested Apply with lambda and arbitrary implicit args.
            Specifically, an application `r.map(x => x)` is destructured into (r, map, args).
            If the receiver r was adapted, it is unwrapped.
            If `map` is an extension method, the nominal receiver is `args.head`.
        """
        private def loop(tree: Tree)(using Context): Option[(Tree, Symbol, List[Tree])] =
            match tree:
            case Apply(fun, Lambda(_ :: Nil, _) :: Nil as args):
                match tree.removeAttachment(TrailingForMap):
                case Some(_):
                    match fun:
                    case MapCall(f, sym, args): Some((f, sym, args))
                    case _: `None`
                case _: `None`
            case Apply(fun, _):
                match fun.tpe:
                case (mt: MethodType) if mt.isImplicitMethod: loop(fun)
                case _: `None`
            case TypeApply(fun, _): loop(fun)
            case _: `None`
        end loop

        def unapply(tree: Apply)(using Context): Option[(Tree, Symbol, List[Tree])] =
            match tree.tpe:
            case (_: MethodOrPoly): `None`
            case _: loop(tree)

    private object Lambda:
        def unapply(tree: Tree)(using Context): Option[(List[ValDef], Tree)] =
            match tree:
            case Block(List(defdef: DefDef), Closure(Nil, ref, _)) if ref.symbol == defdef.symbol and not defdef.paramss.exists(_.forall(_.isType)):
                Some((defdef.termParamss.flatten, defdef.rhs))
            case _: `None`

    private object MapCall:
        def unapply(tree: Tree)(using Context): Option[(Tree, Symbol, List[Tree])] =
            def loop(tree: Tree, args: List[Tree]): Option[(Tree, Symbol, List[Tree])] =
                match tree:
                case Ident(nme.map) if tree.symbol.`is`(Extension): Some((EmptyTree, tree.symbol, args))
                case Select(f, nme.map): Some((f, tree.symbol, args))
                case Apply(fn, args): loop(fn, args)
                case TypeApply(fn, _): loop(fn, args)
                case _: `None`

            loop(tree, Nil)

    private object Converted:
        def unapply(tree: Tree)(using Context): Option[Tree] =
            match tree:
            case Apply(Apply(_, _) as fn, _): unapply(fn)
            case Apply(fn, r :: Nil) if fn.symbol.`is`(Implicit) or fn.symbol.name == nme.apply and fn.symbol.owner.derivesFrom(defn.ConversionClass):
                Some(r)
            case TypeApply(fn, _): unapply(fn)
            case _: `None`
