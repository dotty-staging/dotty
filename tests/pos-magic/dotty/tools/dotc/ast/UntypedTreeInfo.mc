# package dotty.tools
# package dotc
# package ast
from .core import *
from .Flags import *
from .Trees import *
from .Types import *
from .Contexts import *
from .Names import *
from .StdNames import *
from .NameOps import *
from .Symbols import *
from .Annotations import Annotation
from .NameKinds import ContextBoundParamName
from .typer import ConstFold
from .reporting import trace
from .config import Feature
from .util import SrcPos
from .Decorators import *
from .Constants import Constant
from scala.collection import mutable
from scala.annotation import tailrec

trait UntypedTreeInfo extends TreeInfo[Untyped]:
    val self: Trees.Instance[Untyped]
    private val _self_ : {self} = self
    from .untpd import *

    override open def unsplice(tree: Tree): Tree =
        """ The underlying tree when stripping any TypedSplice or Parens nodes"""
        match tree:
        case TypedSplice(tree1): tree1
        case Parens(tree1): unsplice(tree1)
        case _: tree

    open def refersTo(arg: Tree, param: ValDef)(using Context): Boolean =
        """ Does `arg` refer to param, either directly or after stripping a spread?"""
        match arg:
        case Ident(name): name == param.name
        case Typed(arg1, _) if isSpread(arg): refersTo(arg1, param)
        case _: False

    open def functionWithUnknownParamType(tree: Tree): Option[Tree] =
        match tree:
        case Function(args, _):
            if:
                args.exists:
                    case ValDef(_, tpt, _): tpt.isEmpty
                    case _: False
            : Some(tree)
            else: `None`
        case Match(EmptyTree, _): Some(tree)
        case Block(Nil, expr): functionWithUnknownParamType(expr)
        case NamedArg(_, expr): functionWithUnknownParamType(expr)
        case _: `None`

    open def isFunctionWithUnknownParamType(tree: Tree): Boolean =
        functionWithUnknownParamType(tree).isDefined

    open def isFunction(tree: Tree): Boolean =
        match tree:
        case Function(_, _) | Match(EmptyTree, _): True
        case Block(Nil, expr): isFunction(expr)
        case _: False

    open def isContextualClosure(tree: Tree)(using Context): Boolean =
        """ Is `tree` an context function or closure, possibly nested in a block?"""
        match unsplice(tree):
        case (tree: FunctionWithMods): tree.mods.`is`(Given)
        case Function((param: untpd.ValDef) :: _, _): param.mods.`is`(Given)
        case Closure(_, meth, _): True
        case Block(Nil, expr): isContextualClosure(expr)
        case Block(DefDef(nme.ANON_FUN, params :: _, _, _) :: Nil, cl: Closure): isUsingClause(params)
        case _: False

    open def isConsumeAnnot(tree: Tree)(using Context): Boolean =
        match unsplice(tree):
        case Apply(Select(New(Select(Select(Select(Select(Ident(nme.ROOTPKG), nme.scala), nme.caps), nme.internal), tpnme.consume)), _), _):
            True
        case _: False

    private def defKind(tree: Tree)(using Context): FlagSet =
        """  The largest subset of {NoInits, PureInterface} that a
             trait or class enclosing this statement can have as flags.
        """
        match unsplice(tree):
        case EmptyTree | (_: Import): NoInitsInterface
        case (tree: TypeDef):
            if tree.isClassDef: if Feature.shouldBehaveAsScala2: EmptyFlags else: NoInits else: NoInitsInterface
        case (tree: DefDef):
            if:
                tree.unforcedRhs == EmptyTree and tree.paramss.forall:
                    case ValDefs(vparams): vparams.forall(_.rhs.isEmpty)
                    case _: True
            : NoInitsInterface
            else if Feature.shouldBehaveAsScala2: EmptyFlags
            else: NoInits
        case (tree: ValDef): if (tree.unforcedRhs == EmptyTree): NoInitsInterface else: EmptyFlags
        case _: EmptyFlags

    open def bodyKind(body: List[Tree])(using Context): FlagSet =
        """  The largest subset of {NoInits, PureInterface} that a
             trait or class with this body can have as flags.
        """
        body.foldLeft(NoInitsInterface)((fs, stat) => fs & defKind(stat))

    open def hasDerivedTree(tree: Tree)(using Context): Boolean =
        """ Is `tree` a DerivedTypeTree, possibly followed by type arguments?"""
        match tree:
        case (tree: DerivedTypeTree): True
        case AppliedTypeTree(tpt, _): hasDerivedTree(tpt)
        case _: False

    type VarInfo = (NameTree, Tree)
    """ Info of a variable in a pattern: The named tree and its type"""

    object IdPattern:
        """ An extractor for trees of the form `id` or `id: T` or `_: T` (but not `_`)"""
        def unapply(tree: Tree)(using Context): Option[VarInfo] =
            match tree:
            case (id: Ident) if id.name != nme.WILDCARD: Some((id, TypeTree()))
            case Typed(id: Ident, tpt): Some((id, tpt))
            case _: `None`

    object TuplePattern:
        """ An extractor for trees of the form `(...)` or `(...): T`."""
        def unapply(tree: Tree)(using Context): Option[(List[Tree], Tree)] =
            match tree:
            case Tuple(elems): Some((elems, TypeTree()))
            case Typed(Tuple(elems), tpt): Some((elems, tpt))
            case _: `None`

    object ImpureByNameTypeTree:
        """ Under pureFunctions: A builder and extractor for `=> T`, which is an alias for `->{any} T`.
            Only trees of the form `=> T` are matched; trees written directly as `->{any} T`
            are ignored by the extractor.
        """
        def apply(tp: Tree)(using Context): untpd.ByNameTypeTree =
            untpd.ByNameTypeTree:
                untpd.CapturesAndResult(untpd.captureRoot.withSpan(tp.span.startPos) :: Nil, tp)

        def unapply(tp: Tree)(using Context): Option[Tree] =
            match tp:
            case untpd.ByNameTypeTree(untpd.CapturesAndResult(Select(_, nme.any) :: Nil as id, result)) if id.span == result.span.startPos:
                Some(result)
            case _: `None`
    end ImpureByNameTypeTree

    open def flagSourcePos(mdef: DefTree, flag: FlagSet): SrcPos =
        """ The position of the modifier associated with given flag in this definition."""
        mdef.mods.mods.find(_.flags == flag).getOrElse(mdef).srcPos
