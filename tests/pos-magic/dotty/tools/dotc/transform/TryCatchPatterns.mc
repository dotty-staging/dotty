# package dotty.tools.dotc
# package transform
from core.Contexts import *
from core import Flags
from core.NameKinds import ExceptionBinderName
from core.Symbols import *
from core.StdNames import *
from core.Types import *
from reporting import UnreasonableCatch
from util.chaining import *
from util.Spans import Span
from util import SrcPos
from MegaPhase import MiniPhase
from scala.annotation import tailrec

class TryCatchPatterns extends MiniPhase:
    """ Compiles the cases that can not be handled by primitive catch cases as a common pattern match.
        Also emits warnings for cases that are bad ideas, such as catching Throwable or Error.

        The following code:
          ```
          try { <code> }
          catch {
            <tryCases> // Cases that can be handled by catch
            <patternMatchCases> // Cases starting with first one that can't be handled by catch
          }
          ```
        will become:
          ```
          try { <code> }
          catch {
            <tryCases>
            case e => e match {
              <patternMatchCases>
            }
          }
          ```

        Cases that are not supported include:
         - Applies and unapplies
         - Idents
         - Alternatives
         - `case _: T =>` where `T` is not `Throwable`
    """
    from ast.tpd import *
    from TryCatchPatterns import SimpleMultiCatch
    override def phaseName: String = TryCatchPatterns.name
    override def description: String = TryCatchPatterns.description
    override def runsAfter: Set[String] = Set(ElimRepeated.name)

    override def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case Try(_, cases, _):
            cases.foreach:
                case CaseDef(Typed(_, _), guard, _): assert(guard.isEmpty, "Try case should not contain a guard.")
                case CaseDef(Bind(_, _), guard, _): assert(guard.isEmpty, "Try case should not contain a guard.")
                case c: assert(isDefaultCase(c), "Pattern in Try should be Bind, Typed or default case.")
        case _: ()

    override def transformTry(tree: Try)(using Context): Tree =
        val (tryCases, patternMatchCases) = tree.cases.span(isCatchCase)
        val fallbackCase = mkFallbackPatterMatchCase(patternMatchCases, tree.span)
        cpy.Try(tree)(cases = transformTryCases(tryCases) ++ fallbackCase)

    private def transformTryCases(tryCases: List[CaseDef])(using Context) =
        tryCases.mapConserve:
            case CaseDef(Typed(_, DisjointUnion(types) as tpt), _, _) as cdef:
                cdef.withAttachment(SimpleMultiCatch, types)
            case CaseDef(Bind(_, Typed(_, DisjointUnion(types) as tpt)), _, _) as cdef:
                cdef.withAttachment(SimpleMultiCatch, types)
            case cdef: cdef

    private def isCatchCase(cdef: CaseDef)(using Context): Boolean =
        """ Is this pattern node a catch-all or type-test pattern?"""
        match cdef:
        case CaseDef(Typed(Ident(nme.WILDCARD), tpt), guard, _):
            warnIfUnreasonableCatch(tpt)
            guard == EmptyTree and isSimpleThrowable(tpt)
        case CaseDef(Bind(_, Typed(Ident(nme.WILDCARD), tpt)), guard, _):
            warnIfUnreasonableCatch(tpt)
            guard == EmptyTree and isSimpleThrowable(tpt)
        case _: isDefaultCase(cdef).tap(if _: warnForUnreasonableCatch(cdef))

    private def isSimpleThrowable(tpt: Tree)(using Context): Boolean =
        match tpt:
        case DisjointUnion(types): types.forall(isSimpleThrowable)
        case _: isSimpleThrowable(tpt.tpe)

    @tailrec private def isSimpleThrowable(tp: Type)(using Context): Boolean =
        match tp.strippedDealias:
        case TypeRef(pre, _) as tp:
            (pre == NoPrefix or pre.typeSymbol.isStatic) and #[ Does not require outer class check ]# not tp.symbol.`is`(Flags.Trait)
            and #[ Traits not supported by JVM ]# tp.derivesFrom(defn.ThrowableClass)
        case (tp: AppliedType): isSimpleThrowable(tp.tycon)
        case _: False

    private def mkFallbackPatterMatchCase(patternMatchCases: List[CaseDef], span: Span)(#[implicit]# ctx: Context): Option[CaseDef] =
        if (patternMatchCases.isEmpty): `None`
        else:
            val exName = ExceptionBinderName.fresh()

            val fallbackSelector =
                newSymbol(ctx.owner, exName, Flags.Synthetic | Flags.Case, defn.ThrowableType, coord = span)

            val sel = Ident(fallbackSelector.termRef).withSpan(span)
            val rethrow = CaseDef(EmptyTree, EmptyTree, Throw(ref(fallbackSelector)))
            Some:
                CaseDef(
                    Bind(fallbackSelector, Underscore(fallbackSelector.info).withSpan(span)),
                    EmptyTree,
                    transformFollowing(Match(sel, patternMatchCases ::: rethrow :: Nil))
                )

    private def warnIfUnreasonableCatch(tpt: Tree)(using Context): Unit =
        if ctx.settings.Whas.unreasonableCatch and tpt.tpe <:< defn.ErrorType or tpt.tpe =:= defn.ThrowableType:
            report.warning(UnreasonableCatch(Some(tpt.tpe)), tpt)

    private def warnForUnreasonableCatch(pos: SrcPos)(using Context): Unit =
        if ctx.settings.Whas.unreasonableCatch: report.warning(UnreasonableCatch(`None`), pos)

object TryCatchPatterns:
    val name: String = "tryCatchPatterns"
    val description: String = "compile cases in try/catch"
    from util import Property
    val SimpleMultiCatch: Property.StickyKey[List[Type]] = Property.StickyKey()
