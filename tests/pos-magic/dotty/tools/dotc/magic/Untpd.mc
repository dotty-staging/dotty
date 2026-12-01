# package dotty.tools
# package dotc
# package magic
from .annotation import constructorOnly
from .util import SourceFile
from .core import *
from .Contexts import Context
from .ast import *
from .StdNames import nme
from .Trees import Untyped

trait Untpd extends MagicUntypedTreeInfo:
    """ Untyped trees specific to Magic.

        The Magic parser produces the same untyped trees as the Scala parser wherever
        constructs correspond. The exceptions, which later phases have to handle, are:

        New tree classes (defined below):
         - `Break()`, `Continue()`           for `break`, `continue`
         - `As(pat, id)`                     for the pattern `pat as id`
         - `TryExcept(expr, excepts, fin)`   for `try ... except ... finally`, with
           `Except(tpt, id, rhs)`            for `except tpt as id: rhs`. A bare `except:`
                                             has `tpt = EmptyTree` and `id = Ident(_)`.
         - `With(expr, id, body)`            for `with expr as id: body`. Without `as id`,
                                             `id = Ident(_)`.
         - `PostfixIf(e, cond, elsep)`       for `e if cond else elsep`
         - `PostfixFor(e, enums)`            for comprehensions `[e for p in xs if g]` and
                                             generator arguments `f(e for ...)`. `enums`
                                             consists of `GenFrom`s and guard expressions.
         - `CollectionLiteral(elems, seq)`   for `{...}` literals, and, if `seq` is true, for list
                                             literals `[a, b]` and list patterns `[p, *ps]`.
                                             Dict items are `Thicket(k, v)`.
         - `SetTypeTree(refs)`               for multi-singleton types such as `{1}` or `{`x`, 2}` and
                                             capture sets `{refs}` in types
         - `Retains(tpt, capset)`            for capturing types `T^{refs}`, where `capset` is
                                             `SetTypeTree(refs)`, and for `T^`, where
                                             `capset` is `EmptyTree`.
         - `ReadOnly(ref)`                   for the capability reference `ref.rd`
         - `Only(ref, qualid)`               for the capability reference `ref.only[qualid]`
         - `Exclude(ref, qualid)`            for the capability reference `ref.exclude[qualid]`.
                                             In `Only` and `Exclude`, `qualid` is converted to
                                             a type identifier.
         - `Derive(qualids)`                 for the module statement `derive Q1, ..., Qn`.
                                             Each `qualid` is converted to a type identifier.

        Standard tree classes in non-standard shapes:
         - `Throw(EmptyTree)`                for a bare `raise`
         - `Throw(Thicket(exc, cause))`      for `raise exc from cause`
         - `If(cond, EmptyTree, elsep)`      for a statement-level check `if cond [else elsep]`
         - `PrefixOp(Ident(*), t)`           for spreads: `*xs` in arguments, `*ps` in patterns,
                                             and `*T` in parameter types (with a type name `*`).
                                             Scala uses `Typed(t, Ident(_*))` and
                                             `PostfixOp(T, Ident(*))` instead.
         - `PostfixOp(t, Ident(?))`          for `T?` in types and `e?` in expressions
         - `PrefixOp(Ident(not), e)`         for `not e`
         - `InfixOp(l, op, r)` where `op` is `and`, `or`, `in`, `is`, `not_in` or `is_not`,
                                             for the corresponding logical and comparison operators.
                                             Chained comparisons `a < b < c` are left-nested
                                             `InfixOp`s that still need Python-style expansion.
         - `Import(EmptyTree, [ImportSelector(a, EmptyTree)])`
                                             for `import a` where `a` is an identifier. Scala
                                             uses this shape only with a renaming (`import a as b`).
                                             As in Scala, `import p.a [as b]` is `Import(p, [a [as b]])`,
                                             so it binds `a` (or `b`), not `p` as in Python.
         - `Select(EmptyTree, x)` as an import qualifier, for relative imports `from .x import ...`
                                             and `from .x export ...`
         - `RefinedTypeTree(Typed(Ident(x), T), decls)`
                                             for a named refinement `{x: T with decls}`
         - `ValDef(self, T, EmptyTree)`      as a template statement, for `val self: T`.
                                             `Template.self` stays empty.
         - `ModuleDef(<file name>, ...)`     a synthetic wrapper around top-level statements
                                             unless they all are imports or definitions named
                                             like the file (see `Parser.maybeWrapInModule`).
                                             The wrapper has a `TopLevelWrapper` attachment.
         - `Mod.MagicCase`, `Mod.MagicConsume` modifiers for `case` (only directly before
                                             `class` or `object`) and `consume`
    """
    val self: Trees.Instance[Untyped]
    private val _self_ : {self} = self
    from .untpd import *

    open val TopLevelWrapper: util.Property.Key[Unit] = util.Property.Key()
    """ An attachment for the synthetic module that wraps top-level statements"""

    case class Break()(using @constructorOnly src: SourceFile) extends Tree
    case class Continue()(using @constructorOnly src: SourceFile) extends Tree
    case class As(expr: Tree, id: Ident)(using @constructorOnly src: SourceFile) extends Tree
    case class Except(tpt: Tree, id: Ident, rhs: Tree)(using @constructorOnly src: SourceFile) extends Tree
    case class TryExcept(expr: Tree, excepts: List[Except], finalizer: Tree)(using @constructorOnly src: SourceFile) extends Tree
    case class With(expr: Tree, binding: Tree, body: Tree)(using @constructorOnly src: SourceFile) extends Tree
    case class PostfixIf(expr: Tree, cond: Tree, elsep: Tree)(using @constructorOnly src: SourceFile) extends Tree
    case class PostfixFor(expr: Tree, enums: List[Tree])(using @constructorOnly src: SourceFile) extends Tree
    case class Retains(tpt: Tree, capset: Tree)(using @constructorOnly src: SourceFile) extends Tree
    case class ReadOnly(ref: Tree)(using @constructorOnly src: SourceFile) extends Tree
    case class Only(ref: Tree, qualid: RefTree)(using @constructorOnly src: SourceFile) extends Tree
    case class Exclude(ref: Tree, qualid: RefTree)(using @constructorOnly src: SourceFile) extends Tree
    case class Derive(qualids: List[Tree])(using @constructorOnly src: SourceFile) extends Tree

    case class CollectionLiteral(exprs: List[Tree], seq: Boolean)(using @constructorOnly src: SourceFile) extends Tree
    """ List, set or dict literal.
         @param  seq  it's a list literal
        If Dict, exprs are two-elems Thickets, or if exprs
        consists of a single PostfixFor, its expr part is a two-elem Thicket.
    """

    case class SetTypeTree(elems: List[Tree])(using @constructorOnly src: SourceFile) extends Tree
    """ A set of types or capabilities `{t1, ..., tn}` in a type"""

    open val magicCpy: MagicUntypedTreeCopier = MagicUntypedTreeCopier()

    trait MagicUntypedTreeMap(cpy: MagicUntypedTreeCopier = magicCpy) extends TreeMap:
        override open def transformMoreCases(tree: Tree)(using Context): Tree =
            match tree:
            case Break(): tree
            case Continue(): tree
            case As(expr: Tree, id: Ident): cpy.As(tree)(transform(expr), transformSub(id))
            case Except(tpt: Tree, id: Ident, rhs: Tree):
                cpy.Except(tree)(transform(tpt), transformSub(id), transform(rhs))
            case TryExcept(expr, excepts, finalizer):
                cpy.TryExcept(tree)(transform(expr), transformSub(excepts), transform(finalizer))
            case With(expr, id, body): cpy.With(tree)(transform(expr), transform(id), transform(body))
            case PostfixIf(expr, cond, elsep):
                cpy.PostfixIf(tree)(transform(expr), transform(cond), transform(elsep))
            case PostfixFor(expr, enums): cpy.PostfixFor(tree)(transform(expr), transform(enums))
            case CollectionLiteral(exprs, seq): cpy.CollectionLiteral(tree)(transform(exprs), seq)
            case SetTypeTree(elems): cpy.SetTypeTree(tree)(transform(elems))
            case Retains(tpt, capset): cpy.Retains(tree)(transform(tpt), transform(capset))
            case ReadOnly(ref): cpy.ReadOnly(tree)(transform(ref))
            case Only(ref, qualid): cpy.Only(tree)(transform(ref), transformSub(qualid))
            case Exclude(ref, qualid): cpy.Exclude(tree)(transform(ref), transformSub(qualid))
            case Derive(qualids): cpy.Derive(tree)(transform(qualids))

    trait MagicUntypedTreeAccumulator[X] extends TreeAccumulator[X]:
        override open def foldMoreCases(x: X, tree: Tree)(using Context): X =
            match tree:
            case Break() | Continue(): x
            case As(expr, id): self(self(x, expr), id)
            case Except(tpt, id, rhs): self(self(self(x, tpt), id), rhs)
            case TryExcept(expr, excepts, finalizer): self(self(self(x, expr), excepts), finalizer)
            case With(expr, binding, body): self(self(self(x, expr), binding), body)
            case PostfixIf(expr, cond, elsep): self(self(self(x, expr), cond), elsep)
            case PostfixFor(expr, enums): self(self(x, expr), enums)
            case CollectionLiteral(exprs, _): self(x, exprs)
            case SetTypeTree(elems): self(x, elems)
            case Retains(tpt, capset): self(self(x, tpt), capset)
            case ReadOnly(ref): self(x, ref)
            case Only(ref, qualid): self(self(x, ref), qualid)
            case Exclude(ref, qualid): self(self(x, ref), qualid)
            case Derive(qualids): self(x, qualids)
            case _: super.foldMoreCases(x, tree)

    open class MagicUntypedTreeCopier extends untpd.UntypedTreeCopier:
        open def As(tree: Tree)(expr: Tree, id: Ident): Tree =
            match tree:
            case (tree: As) if (expr `eq` tree.expr) and (id `eq` tree.id): tree
            case _: finalize(tree, self[Untpd].As(expr, id)(using tree.source))

        open def Except(tree: Tree)(tpt: Tree, id: Ident, rhs: Tree): Tree =
            match tree:
            case (tree: Except) if (tpt `eq` tree.tpt) and (id `eq` tree.id) and (rhs `eq` tree.rhs): tree
            case _: finalize(tree, self[Untpd].Except(tpt, id, rhs)(using tree.source))

        open def TryExcept(tree: Tree)(expr: Tree, excepts: List[Except], finalizer: Tree): Tree =
            match tree:
            case (tree: TryExcept) if (expr `eq` tree.expr) and (excepts `eq` tree.excepts) and (finalizer `eq` tree.finalizer):
                tree
            case _: finalize(tree, self[Untpd].TryExcept(expr, excepts, finalizer)(using tree.source))

        open def With(tree: Tree)(expr: Tree, binding: Tree, body: Tree): Tree =
            match tree:
            case (tree: With) if (expr `eq` tree.expr) and (binding `eq` tree.binding) and (body `eq` tree.body):
                tree
            case _: finalize(tree, self[Untpd].With(expr, binding, body)(using tree.source))

        open def PostfixIf(tree: Tree)(expr: Tree, cond: Tree, elsep: Tree): Tree =
            match tree:
            case (tree: PostfixIf) if (expr `eq` tree.expr) and (cond `eq` tree.cond) and (elsep `eq` tree.elsep):
                tree
            case _: finalize(tree, self[Untpd].PostfixIf(expr, cond, elsep)(using tree.source))

        open def PostfixFor(tree: Tree)(expr: Tree, enums: List[Tree]): Tree =
            match tree:
            case (tree: PostfixFor) if (expr `eq` tree.expr) and (enums `eq` tree.enums): tree
            case _: finalize(tree, self[Untpd].PostfixFor(expr, enums)(using tree.source))

        open def CollectionLiteral(tree: Tree)(exprs: List[Tree], seq: Boolean): Tree =
            match tree:
            case (tree: CollectionLiteral) if (exprs `eq` tree.exprs) and seq == tree.seq: tree
            case _: finalize(tree, self[Untpd].CollectionLiteral(exprs, seq)(using tree.source))

        open def SetTypeTree(tree: Tree)(elems: List[Tree]): Tree =
            match tree:
            case (tree: SetTypeTree) if elems `eq` tree.elems: tree
            case _: finalize(tree, self[Untpd].SetTypeTree(elems)(using tree.source))

        open def Retains(tree: Tree)(tpt: Tree, capset: Tree): Tree =
            match tree:
            case (tree: Retains) if (tpt `eq` tree.tpt) and (capset `eq` tree.capset): tree
            case _: finalize(tree, self[Untpd].Retains(tpt, capset)(using tree.source))

        open def ReadOnly(tree: Tree)(ref: Tree): Tree =
            match tree:
            case (tree: ReadOnly) if ref `eq` tree.ref: tree
            case _: finalize(tree, self[Untpd].ReadOnly(ref)(using tree.source))

        open def Only(tree: Tree)(ref: Tree, qualid: RefTree): Tree =
            match tree:
            case (tree: Only) if (ref `eq` tree.ref) and (qualid `eq` tree.qualid): tree
            case _: finalize(tree, self[Untpd].Only(ref, qualid)(using tree.source))

        open def Exclude(tree: Tree)(ref: Tree, qualid: RefTree): Tree =
            match tree:
            case (tree: Exclude) if (ref `eq` tree.ref) and (qualid `eq` tree.qualid): tree
            case _: finalize(tree, self[Untpd].Exclude(ref, qualid)(using tree.source))

        open def Derive(tree: Tree)(qualids: List[Tree]): Tree =
            match tree:
            case (tree: Derive) if qualids `eq` tree.qualids: tree
            case _: finalize(tree, self[Untpd].Derive(qualids)(using tree.source))
