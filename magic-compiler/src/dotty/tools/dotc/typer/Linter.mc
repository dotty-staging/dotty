# package dotty.tools
# package dotc
# package typer
from .core import *
from .Types import *
from .Contexts import *
from .Symbols import *
from .Flags import *
from .Constants import *
from .reporting import *
from .reporting.messages import ImplausiblePatternWarning, UnusedNonUnitValue
from .Decorators import i

object Linter:
    """ A module for linter checks done at typer"""
    from .ast.tpd import *

    def warnOnInterestingResultInStatement(t: Tree)(using Context): Boolean =
        """ If -Wnonunit-statement is set, warn about statements in blocks that are non-unit expressions.
            @return  true if a warning was issued, false otherwise
        """
        def isUninterestingSymbol(sym: Symbol): Boolean =
            sym == NoSymbol or sym.isConstructor or sym.`is`(Package) or sym.isPackageObject or sym == defn.BoxedUnitClass or sym == defn.AnyClass or sym == defn.AnyRefAlias
            or sym == defn.AnyValClass

        def isUninterestingType(tpe: Type): Boolean =
            tpe == NoType or tpe.typeSymbol == defn.UnitClass or defn.isBottomClass(tpe.typeSymbol) or tpe =:= defn.UnitType or tpe.typeSymbol == defn.BoxedUnitClass or tpe =:= defn.AnyValType or tpe =:= defn.AnyType
            or tpe =:= defn.AnyRefType

        def isJavaApplication(t: Tree): Boolean =
            match t:
            case Apply(f, _): f.symbol.`is`(JavaDefined) and not defn.ObjectClass.isSubClass(f.symbol.owner)
            case _: False

        def checkInterestingShapes(t: Tree): Boolean =
            match t:
            case If(_, thenpart, elsepart): checkInterestingShapes(thenpart) or checkInterestingShapes(elsepart)
            case Block(_, res): checkInterestingShapes(res)
            case Match(_, cases): cases.exists(k => checkInterestingShapes(k.body))
            case _: checksForInterestingResult(t)

        def checksForInterestingResult(t: Tree): Boolean =  # ignore defs  # ctors, package, Unit, Any  # bottom types, Unit, Any  # buf += x  # just a thing
            not t.isDef and not isUninterestingSymbol(t.symbol) and not isUninterestingType(t.tpe) and not isThisTypeResult(t) and not isSuperConstrCall(t)
            and not isJavaApplication(t)
        # Java methods are inherently side-effecting

        # && !treeInfo.hasExplicitUnit(t)           // suppressed by explicit expr: Unit // TODO Should explicit `: Unit` be added as warning suppression?

        if ctx.settings.Whas.nonUnitStatement and not ctx.isAfterTyper and checkInterestingShapes(t):
            where =
                match t:
                case Block(_, res): res
                case If(_, thenpart, Literal(Constant(()))):
                    match thenpart:
                    case Block(_, res): res
                    case _: thenpart
                case _: t

            report.warning(UnusedNonUnitValue(where.tpe), t.srcPos)
            True
        else: False
    end warnOnInterestingResultInStatement

    def warnOnImplausiblePattern(pat: Tree, selType: Type)(using Context): Unit =
        """ If -Wimplausible-patterns is set, warn about pattern values that can match the scrutinee
            type only if there would be some user-defined equality method that equates values of the
            two types.
        """
        # approximate type params with bounds
        def approx =
            new ApproximatingTypeMap:
                var alreadyExpanding: List[TypeRef] := Nil

                def apply(tp: Type) =
                    match tp.dealias:
                    case (tp: TypeRef) if not tp.symbol.isClass:
                        if alreadyExpanding `contains` tp: tp
                        else:
                            saved = alreadyExpanding
                            alreadyExpanding ::= tp
                            res = expandBounds(tp.info.bounds)
                            alreadyExpanding := saved
                            res
                    case _: mapOver(tp)

        # Is it possible that a value of `clsA` is equal to a value of `clsB`?
        #  This ignores user-defined equals methods, but makes an exception
        #  for numeric classes.
        def canOverlap(clsA: ClassSymbol, clsB: ClassSymbol): Boolean =  # this is quite coarse, but matches to what was done before
            clsA.mayHaveCommonChild(clsB) or clsA.isNumericValueClass or clsB.isNumericValueClass

        # Can type `a` possiblly have a common instance with type `b`?
        def canEqual(a: Type, b: Type): Boolean =
            trace(i"canEqual {a} {b}"):
                match b:
                case (_: TypeRef) | (_: AppliedType) if b.typeSymbol.isClass:
                    match a:
                    case (a: TermRef) if a.symbol.isOneOf(Module | Enum):  # fast track
                        (a `frozen_<:<` b) or (a `frozen_<:<` approx(b))
                    case (_: TypeRef) | (_: AppliedType) if a.typeSymbol.isClass:
                        if a.isNullType: not b.isNotNull else: canOverlap(a.typeSymbol.asClass, b.typeSymbol.asClass)
                    case (a: TypeProxy): canEqual(a.superType, b)
                    case (a: AndOrType): canEqual(a.tp1, b) or canEqual(a.tp2, b)
                case (b: TypeProxy): canEqual(a, b.superType)
                case (b: AndOrType):
                    # we lose precision with and/or types, but it's hard to do better and
                    # still compute `canEqual(A & B, B & A) = true`.
                    canEqual(a, b.tp1) or canEqual(a, b.tp2)

        if ctx.settings.Whas.implausiblePatterns and not canEqual(pat.tpe, selType):
            report.warning(ImplausiblePatternWarning(pat, selType), pat.srcPos)
    end warnOnImplausiblePattern
end Linter
