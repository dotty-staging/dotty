# package dotty.tools.dotc
# package transform
from .core import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .Flags import *
from .StdNames import *
from .MegaPhase import *
from .NameKinds import NonLocalReturnKeyName
from .config.SourceVersion import *
from .Decorators import em
from .dotty.tools.dotc.config import MigrationVersion

object NonLocalReturns:
    from .ast.tpd import *
    val name: String = "nonLocalReturns"
    val description: String = "expand non-local returns"

    def isNonLocalReturn(ret: Return)(using Context): Boolean =
        not ret.`from`.symbol.`is`(Label)
        and (ret.`from`.symbol != ctx.owner.enclosingMethod or ctx.owner.`is`(Lazy))

open class NonLocalReturns extends MiniPhase:
    """ Implement non-local returns using NonLocalReturnControl exceptions."""
    override open def phaseName: String = NonLocalReturns.name
    override open def description: String = NonLocalReturns.description
    from .NonLocalReturns import *
    from .ast.tpd import cpy as _, *
    override open def runsAfter: Set[String] = Set(ElimByName.name)

    private def ensureConforms(tree: Tree, pt: Type)(using Context) =
        if (tree.tpe <:< pt): tree else: Erasure.Boxing.adaptToType(tree, pt)

    private def nonLocalReturnControl(using Context) = defn.NonLocalReturnControlClass.typeRef

    private def nonLocalReturnExceptionType(argtype: Type)(using Context) =
        """ The type of a non-local return expression with given argument type"""
        nonLocalReturnControl.appliedTo(argtype)

    private val nonLocalReturnKeys = MutableSymbolMap[TermSymbol]()
    """ A hashmap from method symbols to non-local return keys"""

    private def nonLocalReturnKey(meth: Symbol)(using Context) =
        """ Return non-local return key for given method"""
        nonLocalReturnKeys.getOrElseUpdate(
            meth,
            newSymbol(meth, NonLocalReturnKeyName.fresh(), Synthetic, defn.ObjectType, coord = meth.span)
        )

    private def nonLocalReturnThrow(expr: Tree, meth: Symbol)(using Context) =
        """ Generate a non-local return throw with given return expression from given method.
            I.e. for the method's non-local return key, generate:

              throw new NonLocalReturnControl(key, expr)
            todo: maybe clone a pre-existing exception instead?
            (but what to do about exceptions that miss their targets?)
        """
        Throw:
            New(
                nonLocalReturnControl,
                ref(nonLocalReturnKey(meth)) :: expr.ensureConforms(defn.ObjectType) :: Nil
            )

    private def nonLocalReturnTry(body: Tree, key: TermSymbol, meth: Symbol)(using Context) =
        """ Transform (body, key) to:

            {
              val key = new Object()
              try {
                body
              } catch {
                case ex: NonLocalReturnControl =>
                  if (ex.key().eq(key)) ex.value().asInstanceOf[T]
                  else throw ex
              }
            }
        """
        keyDef = ValDef(key, New(defn.ObjectType, Nil))
        ex = newSymbol(meth, nme.ex, Case, nonLocalReturnControl, coord = body.span)
        pat = BindTyped(ex, nonLocalReturnControl)

        rhs =
            If(
                ref(ex).select(nme.key).appliedToNone.select(nme.eq).appliedTo(ref(key)),
                ref(ex).select(nme.value).ensureConforms(meth.info.finalResultType),
                Throw(ref(ex))
            )

        catches = CaseDef(pat, EmptyTree, rhs) :: Nil
        tryCatch = Try(body, catches, EmptyTree)
        Block(keyDef :: Nil, tryCatch)

    override open def transformDefDef(tree: DefDef)(using Context): Tree =
        match nonLocalReturnKeys.remove(tree.symbol):
        case (key: TermSymbol): cpy.DefDef(tree)(rhs = nonLocalReturnTry(tree.rhs, key, tree.symbol))
        case None: tree

    override open def transformReturn(tree: Return)(using Context): Tree =
        if isNonLocalReturn(tree):
            report.errorOrMigrationWarning(
                em"Non local returns are no longer supported; use `boundary` and `boundary.break` in `scala.util` instead",
                tree.srcPos,
                MigrationVersion.NonLocalReturns
            )
            nonLocalReturnThrow(tree.expr, tree.`from`.symbol).withSpan(tree.span)
        else: tree
