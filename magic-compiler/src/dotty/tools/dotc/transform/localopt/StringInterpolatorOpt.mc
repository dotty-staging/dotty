# package dotty.tools.dotc
# package transform.localopt
from .FormatChecker import TypedFormatChecker
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.printing.Formatting import *
from .dotty.tools.dotc.reporting.messages import BadFormatInterpolation
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc.typer import ConstFold
from scala.Conversion import into

open class StringInterpolatorOpt extends MiniPhase:
    """ MiniPhase to transform s and raw string interpolators from using StringContext to string
        concatenation. Since string concatenation uses the Java String builder, we get a performance
        improvement in terms of these two interpolators.

        More info here:
        https://medium.com/@dkomanov/scala-string-interpolation-performance-21dc85e83afd
    """
    from .tpd import cpy as _, *
    from .StringInterpolatorOpt import *
    override open def phaseName: String = name
    override open def description: String = StringInterpolatorOpt.description

    override open def checkPostCondition(tree: tpd.Tree)(using Context): Unit =
        match tree:
        case (tree: RefTree):
            sym = tree.symbol
            assert(
                not isCompilerIntrinsic(sym),
                i"{tree} in {ctx.owner.showLocated} should have been rewritten by phase {phaseName}"
            )
        case _: ()

    private def isMagicSource(tree: Tree): Boolean = tree.source.ext.isMagic
    """ Is `tree` from a Magic source? The Magic scanner processes escapes in the parts of
        interpolated strings like in other strings, so `s` and `f` must not process them again.
        The source of the tree, not the compilation unit, decides, since inlined code keeps
        the source it comes from.
    """

    private object Literals:
        """ Matches a list of constant literals"""
        def unapply(tree: SeqLiteral)(using Context): Option[List[Literal]] =
            match tree.elems:
            case literals if literals.forall(_.isInstanceOf[Literal]):
                Some(literals.map(_.asInstanceOf[Literal]))
            case _: `None`

    private object StringContextApply:
        def unapply(tree: Select)(using Context): Boolean =
            (tree.symbol `eq` defn.StringContextModule_apply)
            and (tree.qualifier.symbol `eq` defn.StringContextModule)

    private object SOrRawInterpolator:
        """ Matches an s or raw string interpolator.

            The `List[Literal]` in the result is always non-empty (but not the `List[Tree]`).
        """
        def unapply(tree: Tree)(using Context): Option[(List[Literal], List[Tree])] =
            match tree:
            case Apply(Select(Apply(StringContextApply(), List(Literals(strs))), _), List(SeqLiteral(elems, _))) if elems.length == strs.length - 1:
                Some(strs, elems)
            case _: `None`

    #Extract the position from InvalidUnicodeEscapeException
    #which due to bincompat reasons is unaccessible.
    #TODO: remove once there is less restrictive bincompat
    private object InvalidEscapePosition:
        def unapply(t: Throwable): Option[Int] =
            match t:
            case (iee: StringContext.InvalidEscapeException): Some(iee.index)
            case (iae: IllegalArgumentException):
                match iae.getMessage():
                case s"invalid unicode escape at index {index} of {_}": index.toIntOption
                case _: `None`
            case _: `None`

    private object StringContextIntrinsic:
        """ Match trees that resemble s and raw string interpolations. In the case of the s
            interpolator, escapes the string constants. Exposes the string constants as well as
            the variable references.
        """
        def unapply(tree: Apply)(using Context): Option[(List[Literal], List[Tree])] =
            match tree:
            case SOrRawInterpolator(strs, elems):  # tree.symbol == defn.StringContextS
                if tree.symbol == defn.StringContext_raw or isMagicSource(tree): Some(strs, elems)
                else:
                    from .dotty.tools.dotc.util import SourcePosition
                    var stringPosition: SourcePosition := strs.head.sourcePos  # ok because strs is non-empty
                    try:
                        escapedStrs =
                            strs.map: str =>
                                stringPosition := str.sourcePos
                                escaped = StringContext.processEscapes(str.const.stringValue)
                                cpy.Literal(str)(Constant(escaped))

                        Some(escapedStrs, elems)
                    except Throwable as _ex_ :
                        match _ex_ :
                        case InvalidEscapePosition(p) as t:
                            errorSpan = stringPosition.span.startPos.shift(p)
                            errorPosition = stringPosition.withSpan(errorSpan)
                            report.error(t.getMessage() + "\n", errorPosition)
                            `None`
                        case _: raise
            case _: `None`

    override open def transformApply(tree: Apply)(using Context): Tree =
        def mkConcat(strs: List[Literal], elems: List[Tree]): Tree =
            stri = strs.iterator
            elemi = elems.iterator
            var result: Tree := stri.next()

            def concat(tree: Tree): Unit =
                result := result.select(defn.String_+).appliedTo(tree).withSpan(tree.span)

            while elemi.hasNext:
                elem = elemi.next()
                lintToString(elem)
                concat(elem)
                str = stri.next()
                if not str.const.stringValue.isEmpty: concat(str)
            result
        end mkConcat

        def lintToString(t: Tree): Unit =
            def checkIsStringify(tp: Type): Boolean =
                match tp.widen:
                case OrType(tp1, tp2): checkIsStringify(tp1) or checkIsStringify(tp2)
                case tp:
                    not (tp =:= defn.StringType) and:
                        tp =:= defn.UnitType and:
                            report.warning(bfi"interpolated Unit value", t.srcPos)
                            True
                        or not tp.isPrimitiveValueType and:
                            report.warning(bfi"interpolation uses toString", t.srcPos)
                            True

            if ctx.settings.Whas.toStringInterpolated: (checkIsStringify(t.tpe): Unit)

        sym = tree.symbol

        # Test names first to avoid loading scala.StringContext if not used, and common names first
        isInterpolatedMethod =
            match sym.name:
            case nme.s: sym `eq` defn.StringContext_s
            case nme.raw_ : sym `eq` defn.StringContext_raw
            case nme.f: sym `eq` defn.StringContext_f
            case _: False

        # Perform format checking and normalization, then make it StringOps(fmt).format(args1) with tweaked args
        def transformF(fun: Tree, args: Tree): Tree =
            # For f"${arg}%xpart", check format conversions and return (format, args) for String.format(format, args).
            def checked(args0: Tree)(using Context): (Tree, Tree) =
                val (partsExpr, parts) =
                    match fun:
                    case TypeApply(Select(Apply(_, (parts: SeqLiteral) :: Nil), _), _):
                        (parts.elems, local:
                            parts.elems.map:
                                case Literal(Constant(s: String)): s
                        )
                    case _:
                        report.error("Expected statically known StringContext", fun.srcPos)
                        (Nil, Nil)
                val (args, elemtpt) =
                    match args0:
                    case (seqlit: SeqLiteral): (seqlit.elems, seqlit.elemtpt)
                    case _:
                        report.error("Expected statically known argument list", args0.srcPos)
                        (Nil, EmptyTree)
                def literally(s: String) = Literal(Constant(s))
                if parts.lengthIs != args.length + 1:
                    badParts =
                        if parts.isEmpty: "there are no parts"
                        else:
                            s"too {if parts.lengthIs > args.length + 1: "few" else: "many"} arguments for interpolated string"

                    report.error(badParts, fun.srcPos)
                    (literally(""), args0)
                else:
                    checker = TypedFormatChecker(partsExpr, parts, args)
                    val (format, formatArgs) = checker.checked
                    if format.isEmpty: (literally(parts.mkString), args0)  # on error just use unchecked inputs
                    else: (literally(format.mkString), SeqLiteral(formatArgs.toList, elemtpt))
            end checked

            val (fmt, args1) = checked(args)
            resolveConstructor(defn.StringOps.typeRef, List(fmt)).select(nme.format).appliedTo(args1)
        end transformF

        # Starting with Scala 2.13, s and raw are macros in the standard
        # library, so we need to expand them manually.
        # sc.s(args)    -->   standardInterpolator(processEscapes, args, sc.parts)
        # sc.raw(args)  -->   standardInterpolator(x => x,         args, sc.parts)
        def transformS(fun: Tree, args: Tree, isRaw: Boolean): Tree =
            pre =
                match fun:
                case Select(pre, _): pre
                case (intp: Ident): tpd.desugarIdentPrefix(intp)

            stringToString = defn.StringContextModule_processEscapes.info.asInstanceOf[MethodType]

            process =
                tpd.Lambda(
                    stringToString,
                    args => if isRaw: args.head else: ref(defn.StringContextModule_processEscapes).appliedToTermArgs(args)
                )

            evalOnce(pre): sc =>
                parts = sc.select(defn.StringContext_parts)
                ref(defn.StringContextModule_standardInterpolator).appliedToTermArgs(List(process, args, parts))
        end transformS

        # begin transformApply
        if isInterpolatedMethod:
            match (tree: @unchecked):
            case StringContextIntrinsic(strs: List[Literal], elems: List[Tree]): mkConcat(strs, elems)
            case Apply(intp, args :: Nil):
                if sym `eq` defn.StringContext_f: transformF(intp, args)
                else: transformS(intp, args, isRaw = (sym `eq` defn.StringContext_raw) or isMagicSource(tree))
        else:
            match tree.tpe:
            case (_: ConstantType): tree
            case _:
                match ConstFold.Apply(tree).tpe:
                case ConstantType(x): Literal(x).withSpan(tree.span).ensureConforms(tree.tpe)
                case _: tree

    override open def transformSelect(tree: Select)(using Context): Tree =
        match ConstFold.Select(tree).tpe:
        case ConstantType(x): Literal(x).withSpan(tree.span).ensureConforms(tree.tpe)
        case _: tree

object StringInterpolatorOpt:
    val name: String = "interpolators"
    val description: String = "optimize s, f, and raw string interpolators"

    def isCompilerIntrinsic(sym: Symbol)(using Context): Boolean =
        """ Is this symbol one of the s, f or raw string interpolator?"""
        sym == defn.StringContext_s or sym == defn.StringContext_f or sym == defn.StringContext_raw

    extension (sc: StringContext):
        def bfi(args: *into[Shown])(using Context): BadFormatInterpolation =
            BadFormatInterpolation(i(sc)(*args))
