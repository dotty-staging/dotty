# package dotty.tools.dotc
# package typer
from .dotty.tools.dotc.ast import Trees, tpd
from .core import *
from .core.TypeErrors import TypeError
from .Types import *
from .Contexts import *
from .Flags import *
from .Symbols import *
from .Trees import *
from .Decorators import *
from .Variances import *
from .NameKinds import *
from .util import NoSourcePosition, SrcPos
from .config.Printers import variances
from .config.Feature import migrateTo3
from .reporting import trace
from .printing.Formatting import hl
from scala.compiletime import uninitialized

object VarianceChecker:
    """ Provides `check` method to check that all top-level definitions
        in tree are variance correct. Does not recurse inside methods.
        The method should be invoked once for each Template.
    """
    case class VarianceError(tvar: Symbol, required: Variance)
    def check(tree: tpd.Tree)(using Context): Unit = VarianceChecker().Traverser.traverse(tree)

    def checkLambda(tree: tpd.LambdaTypeTree, bounds: TypeBounds)(using Context): Unit =
        """ Check that variances of type lambda correspond to their occurrences in its body.
            Note: this is achieved by a mechanism separate from checking class type parameters.
            Question: Can the two mechanisms be combined in one?
        """
        def checkType(tpe: Type): Unit =
            match tpe:
            case (tl: HKTypeLambda) if tl.isDeclaredVarianceLambda:
                checkOK =
                    new TypeAccumulator[Boolean]:
                        def paramVarianceSign(tref: TypeParamRef) = tl.typeParams(tref.paramNum).paramVarianceSign

                        def error(tref: TypeParamRef) =
                            paramName = tl.paramNames(tref.paramNum).toTermName
                            v = paramVarianceSign(tref)
                            pos = tree.tparams.find(_.name.toTermName == paramName).map(_.srcPos).getOrElse(tree.srcPos)
                            report.error(
                                em"{varianceLabel(v)} type parameter {paramName} occurs in {varianceLabel(variance)} position in {tl.resType}",
                                pos
                            )

                        def apply(x: Boolean, t: Type) =
                            x and:
                                match t:
                                case (tref: TypeParamRef) if tref.binder `eq` tl:
                                    varianceConforms(variance, paramVarianceSign(tref)) or:
                                        error(tref)
                                        False
                                case AnnotatedType(_, annot) if annot.symbol == defn.UncheckedVarianceAnnot: x
                                case _: foldOver(x, t)

                checkOK(True, tl.resType)
            case _: ()
        end checkType

        checkType(bounds.lo)
        checkType(bounds.hi)
    end checkLambda

open class VarianceChecker(using Context):
    from .VarianceChecker import *
    from .tpd import *

    private object Validator extends TypeAccumulator[Option[VarianceError]]:
        private var base: Symbol := uninitialized

        def relativeVariance(tvar: Symbol, base: Symbol, v: Variance = Covariant): Variance =
            """ The variance of a symbol occurrence of `tvar` seen at the level of the definition of `base`.
                The search proceeds from `base` to the owner of `tvar`.
                Initially the state is covariant, but it might change along the search.
            """
            #[trace(i"relative variance of $tvar wrt $base, so far: $v")]# if base == tvar.owner: v
            else if base.`is`(Param) and base.owner.isTerm and not base.owner.isAllOf(PrivateLocal):
                relativeVariance(tvar, paramOuter(base.owner), flip(v))
            else if base.owner.isTerm or base.owner.`is`(Package) or base.isAllOf(PrivateLocal): Bivariant
            else if base.isAliasType: relativeVariance(tvar, base.owner, Invariant)
            else: relativeVariance(tvar, base.owner, v)

        private def paramOuter(meth: Symbol) =
            """ The next level to take into account when determining the
                relative variance with a method parameter as base. The method
                is always skipped. If the method is a constructor, we also skip
                its class owner, because constructors are not checked for variance
                relative to the type parameters of their own class. On the other
                hand constructors do count for checking the variance of type parameters
                of enclosing classes. I believe the Scala 2 rules are too lenient in
                that respect.
            """
            if (meth.isConstructor): meth.owner.owner else: meth.owner

        private def checkVarianceOfSymbol(tvar: Symbol): Option[VarianceError] =
            """ Check variance of abstract type `tvar` when referred from `base`."""
            relative = relativeVariance(tvar, base)
            if (relative == Bivariant): `None`
            else:
                required =
                    if variance == 1: relative
                    else if variance == -1: flip(relative)
                    else: Invariant

                def tvar_s = s"{tvar} ({varianceLabel(tvar.flags)} {tvar.showLocated})"

                def base_s =
                    s"{base} in {base.owner}" + (if (base.owner.isClass): "" else: " in " + base.owner.enclosingClass)

                report.log(s"verifying {tvar_s} is {varianceLabel(required)} at {base_s}")
                report.log(s"relative variance: {varianceLabel(relative)}")
                report.log(s"current variance: {self.variance}")
                report.log(s"owner chain: {base.ownersIterator.toList}")
                if (tvar.isOneOf(required)): `None` else: Some(VarianceError(tvar, required))

        def apply(status: Option[VarianceError], tp: Type): Option[VarianceError] =
            apply(status, tp, NoSourcePosition)

        def apply(status: Option[VarianceError], tp: Type, pos: SrcPos): Option[VarianceError] =
            """ For PolyTypes, type parameters are skipped because they are defined
                explicitly (their TypeDefs will be passed here.) For MethodTypes, the
                same is true of the parameters (ValDefs).
            """
            trace(s"variance checking {tp} of {base} at {variance}", variances):
                ctx.handleRecursive("variance check of", tp, pos):
                    if (status.isDefined): status
                    else:
                        match tp:
                        case (tp: TypeRef):
                            sym = tp.symbol
                            if (sym.isOneOf(VarianceFlags) and base.isContainedIn(sym.owner)): checkVarianceOfSymbol(sym)
                            else:
                                match sym.info:
                                case MatchAlias(_): foldOver(status, tp)
                                case TypeAlias(alias): self(status, alias)
                                case _: foldOver(status, tp)
                        case AnnotatedType(_, annot) if annot.symbol == defn.UncheckedVarianceAnnot: status
                        case (tp: ClassInfo): foldOver(status, tp.parents)
                        case _: foldOver(status, tp)

        def checkInfo(info: Type, pos: SrcPos): Option[VarianceError] =
            match info:
            case (info: MethodOrPoly): checkInfo(info.resultType, pos)  # params will be checked in their TypeDef or ValDef nodes.
            case _: apply(`None`, info, pos)

        def validateDefinition(base: Symbol, pos: SrcPos): Option[VarianceError] =
            savedBase = self.base
            self.base := base
            savedVariance = variance

            def isLocal =
                base.isAllOf(PrivateLocal)
                or base.`is`(Private) and not base.hasAnnotation(defn.AssignedNonLocallyAnnot)

            if base.isMutableVar and not isLocal:
                base.removeAnnotation(defn.AssignedNonLocallyAnnot)
                variance := 0
            try: checkInfo(base.info, pos)
            finally:
                self.base := savedBase
                self.variance := savedVariance

    private object Traverser extends TreeTraverser:
        def checkVariance(sym: Symbol, pos: SrcPos) =
            match Validator.validateDefinition(sym, pos):
            case Some(VarianceError(tvar, required)):
                def msg =
                    enumAddendum =
                        towner = tvar.owner
                        if towner.isAllOf(EnumCase) and towner.isClass and tvar.`is`(Synthetic):
                            example =
                                "See an example at https://docs.scala-lang.org/scala3/reference/enums/adts.html#parameter-variance-of-enums"

                            i"\n{hl("enum case")} {towner.name} requires explicit declaration of {tvar} to resolve this issue.\n{example}"
                        else: ""

                    privateParamAddendum =
                        if sym.flags.`is`(ParamAccessor) and sym.flags.`is`(Private):
                            varOrVal = if sym.`is`(Mutable): "var" else: "val"
                            varFieldInstead = if sym.`is`(Mutable): " and add\na field inside the class instead" else: ""
                            s"\n                 |\n                 |Implementation limitation: {hl(f"private {varOrVal}")} parameters cannot be inferred to be local\n                 |and therefore are always variance-checked.\n                 |\n                 |Potential fix: remove the {hl(f"private {varOrVal}")} modifiers on the parameter {sym.name}{varFieldInstead}.\n               ".stripMargin
                        else: ""

                    em"{varianceLabel(tvar.flags)} {tvar} occurs in {varianceLabel(required)} position in type {sym.info} of {sym}{enumAddendum}{privateParamAddendum}"

                # patch(Span(pos.end), " @scala.annotation.unchecked.uncheckedVariance")
                # Patch is disabled until two TODOs are solved:
                # TODO use an import or shorten if possible
                # TODO need to use a `:' if annotation is on term
                if (migrateTo3 and (sym.owner.isConstructor or sym.ownersIterator.exists(_.isAllOf(ProtectedLocal)))):
                    report.migrationWarning(
                        msg.prepend("According to new variance rules, this is no longer accepted; need to annotate with @uncheckedVariance\n"),
                        pos
                    )
                else: report.error(msg, pos)
            case `None`: ()

        override def traverse(tree: Tree)(using Context): Unit =
            match tree:
            case (defn: MemberDef):
                sym = tree.symbol

                # No variance check for private/protected[this] methods/values.
                def skip =  # TODO: should we exclude all synthetic members?  # local class parameters are construction only
                    not sym.exists or sym.name.`is`(InlineAccessorName) or sym.isAllOf(LocalParamAccessor)
                    or sym.`is`(TypeParam) and sym.owner.isClass
                # already taken care of in primary constructor of class

                if skip:
                    report.debuglog(s"Skipping variance check of {sym.showDcl}")
                    return
                try:
                    match tree:
                    case (tree: TypeDef):
                        checkVariance(sym, tree.srcPos)
                        match tree.rhs:
                        case (rhs: Template): traverseChildren(rhs)
                        case _: ()
                    case (tree: ValDef): checkVariance(sym, tree.srcPos)
                    case DefDef(_, paramss, _, _):
                        checkVariance(sym, tree.srcPos)
                        paramss.foreach(_.foreach(traverse))
                    case _: ()
                except TypeError as ex: report.error(ex, tree.srcPos.focus)
            case _: ()
