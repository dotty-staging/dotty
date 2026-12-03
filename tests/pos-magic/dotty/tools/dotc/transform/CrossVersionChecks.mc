# package dotty.tools
# package dotc
# package transform
from .core import *
from .Annotations import Annotation
from .Symbols import *
from .Types import *
from .Contexts import *
from .Flags import *
from .Decorators import *
from .StdNames import *
from .reporting import *
from .reporting.messages import IllegalUnrollPlacement, SymbolChangedSemanticsInVersion, SymbolHasUnparsableVersionNumber
from .NullOpsDecorator import *
from .util import SrcPos
from .config import ScalaVersion, Feature
from .config.ScalaVersion import NoScalaVersion
from .MegaPhase import MiniPhase
from scala.util import Failure, Success
from .ast import tpd

open class CrossVersionChecks extends MiniPhase:
    from .tpd import *
    from .CrossVersionChecks import *
    override open def phaseName: String = CrossVersionChecks.name
    override open def description: String = CrossVersionChecks.description

    # Note: if a symbol has both @deprecated and @migration annotations and both
    # warnings are enabled, only the first one checked here will be emitted.
    # I assume that's a consequence of some code trying to avoid noise by suppressing
    # warnings after the first, but I think it'd be better if we didn't have to
    # arbitrarily choose one as more important than the other.
    private def checkUndesiredProperties(sym: Symbol, pos: SrcPos)(using Context): Unit =
        checkRef(sym, pos)
        xMigrationValue = ctx.settings.Xmigration.value
        if xMigrationValue != NoScalaVersion: checkMigration(sym, pos, xMigrationValue)
    end checkUndesiredProperties

    private def checkExperimentalAndDeprecatedAnnots(sym: Symbol)(using Context): Unit =
        if sym.exists:
            for annot in sym.annotations:
                # Check whether the annotation itself is deprecated,
                if annot.symbol.isDeprecated: checkDeprecatedRef(annot.symbol, annot.tree.srcPos)
                # and whether the annotation constructor is.
                if annot.tree.symbol.isDeprecated: checkDeprecatedRef(annot.tree.symbol, annot.tree.srcPos)
            if not sym.isInExperimentalScope:
                for annot in sym.annotations:
                    if annot.symbol.isExperimental: Feature.checkExperimentalDef(annot.symbol, annot.tree)

    private def checkMigration(sym: Symbol, pos: SrcPos, xMigrationValue: ScalaVersion)(using Context): Unit =
        """ If @migration is present (indicating that the symbol has changed semantics between versions),
            emit a warning.
        """
        for annot in sym.getAnnotation(defn.MigrationAnnot):
            migrationVersion = ScalaVersion.parse(annot.argumentConstant(1).get.stringValue)
            match migrationVersion:
            case Success(symVersion) if xMigrationValue < symVersion:
                msg = annot.argumentConstant(0).get.stringValue
                report.warning(SymbolChangedSemanticsInVersion(sym, symVersion, msg), pos)
            case Failure(ex): report.warning(SymbolHasUnparsableVersionNumber(sym, ex.getMessage.nn), pos)
            case _: ()

    private def checkDeprecatedOvers(tree: Tree)(using Context): Unit =
        """ Check that a deprecated val or def does not override a
            concrete, non-deprecated method.  If it does, then
            deprecation is meaningless.
        """
        symbol = tree.symbol
        if (symbol.isDeprecated):
            concrOvers =
                symbol.allOverriddenSymbols.filter(sym => not sym.isDeprecated and not sym.`is`(Deferred))

            if (not concrOvers.isEmpty):
                report.deprecationWarning(
                    em"{symbol} overrides concrete, non-deprecated definition(s):\n              |    {concrOvers.map(_.name).mkString(", ")}",
                    tree.srcPos
                )

    open def checkDeprecatedInheritance(parents: List[Tree])(using Context): Unit =
        """ ???"""
        for parent in parents:
            val psym = parent.tpe.classSymbol
            for annot in psym.getAnnotation(defn.DeprecatedInheritanceAnnot):
                if not skipDeprecation(psym):
                    msg = annot.argumentConstantString(0).map(msg => s": {msg}").getOrElse("")
                    since = annot.argumentConstantString(1).map(version => s" (since: {version})").getOrElse("")
                    composed = em"inheritance from {psym} is deprecated{since}{msg}"
                    report.deprecationWarning(composed, parent.srcPos, origin = psym.showFullName)

    private def unrollError(pos: SrcPos)(using Context): Unit =
        report.error(IllegalUnrollPlacement(`None`), pos)

    private def checkUnrollAnnot(annotSym: Symbol, pos: SrcPos)(using Context): Unit =
        if annotSym == defn.UnrollAnnot: unrollError(pos)

    private def checkUnrollMemberDef(memberDef: MemberDef)(using Context): Unit =
        sym = memberDef.symbol
        if sym.hasAnnotation(defn.UnrollAnnot) and not (sym.isTerm and sym.`is`(Param)):
            normSym = if sym.`is`(ModuleVal): sym.moduleClass else: sym
            unrollError(normSym.srcPos)

    override open def transformValDef(tree: ValDef)(using Context): ValDef =
        checkUnrollMemberDef(tree)
        checkDeprecatedOvers(tree)
        checkExperimentalAndDeprecatedAnnots(tree.symbol)
        tree

    override open def transformDefDef(tree: DefDef)(using Context): DefDef =
        checkUnrollMemberDef(tree)
        checkDeprecatedOvers(tree)
        checkExperimentalAndDeprecatedAnnots(tree.symbol)
        tree

    override open def transformTypeDef(tree: TypeDef)(using Context): TypeDef =
        # TODO do we need to check checkDeprecatedOvers(tree)?
        checkUnrollMemberDef(tree)
        checkExperimentalAndDeprecatedAnnots(tree.symbol)
        tree

    override open def transformTemplate(tree: tpd.Template)(using Context): tpd.Tree =
        checkDeprecatedInheritance(tree.parents)
        tree

    override open def transformIdent(tree: Ident)(using Context): Ident =
        checkUndesiredProperties(tree.symbol, tree.srcPos)
        tree

    override open def transformSelect(tree: Select)(using Context): Select =
        checkUndesiredProperties(tree.symbol, tree.srcPos)
        tree

    override open def transformNew(tree: New)(using Context): New =
        checkUndesiredProperties(tree.tpe.typeSymbol, tree.srcPos)
        tree

    override open def transformTypeTree(tree: TypeTree)(using Context): TypeTree =
        tpe = tree.tpe
        tpe.foreachPart:
            case TypeRef(_, sym: Symbol):
                if tree.span.isSourceDerived: checkDeprecatedRef(sym, tree.srcPos)
                checkExperimentalRef(sym, tree.srcPos)
                checkPreviewFeatureRef(sym, tree.srcPos)
            case TermRef(_, sym: Symbol):
                if tree.span.isSourceDerived: checkDeprecatedRef(sym, tree.srcPos)
                checkExperimentalRef(sym, tree.srcPos)
                checkPreviewFeatureRef(sym, tree.srcPos)
            case AnnotatedType(_, annot): checkUnrollAnnot(annot.symbol, tree.srcPos)
            case _: ()
        tree

    override open def transformOther(tree: Tree)(using Context): Tree =
        inPackage = ctx.owner.`is`(Package) or ctx.owner.isPackageObject
        if not (inPackage and tree.isInstanceOf[ImportOrExport] and Feature.isExperimentalEnabledByImport):  # Find references in type trees and imports
            tree.foreachSubTree:
                case (tree: Ident): transformIdent(tree)
                case (tree: Select): transformSelect(tree)
                case (tree: TypeTree): transformTypeTree(tree)
                case _: ()
        match tree:
        case Annotated(_, annot):
            checkUnrollAnnot(annot.tpe.typeSymbol, tree.srcPos)
            tree
        case tree: tree
end CrossVersionChecks

object CrossVersionChecks:
    val name: String = "crossVersionChecks"
    val description: String = "check issues related to deprecated and experimental"

    def checkSignaturePolymorphicCast(tree: tpd.TypeApply)(using Context): Unit =
        """ In `sigPoly(args).asInstanceOf[T]`, the call returns Object unless the cast's expected type set its
            result type, which is deprecated. Unlike in Java, the cast itself does not set the result type.
        """
        match tree:
        case tpd.TypeApply(tpd.Select(tpd.Apply(fn, _) as app, nme.asInstanceOf_), targ :: Nil):
            sigPoly = fn.symbol.originalSignaturePolymorphic
            if sigPoly.exists and sigPoly.info.resultType.stripNull().isRef(defn.ObjectClass):
                def erasesToObject(tp: Type) = TypeErasure.erasure(tp).isRef(defn.ObjectClass)
                name = sigPoly.symbol.name
                resTp = app.tpe.widen
                if not erasesToObject(resTp):
                    report.deprecationWarning(
                        em"using the cast to set the result type of signature polymorphic method {name} is deprecated;\n                |use a type ascription instead: `(... : {resTp.stripNull()})`",
                        app.srcPos
                    )
                else if not erasesToObject(targ.tpe):
                    report.warning(
                        em"the cast does not set the result type of signature polymorphic method {name}, the call returns Object;\n                |use a type ascription instead: `(... : {targ.tpe})`",
                        app.srcPos
                    )
        case _: ()

    def checkRef(sym: Symbol, pos: SrcPos)(using Context): Unit =
        """ Check that a reference to an experimental definition with symbol `sym` meets cross-version constraints
            for `@deprecated`, `@experimental` and `@preview`.
        """
        checkDeprecatedRef(sym, pos)
        checkExperimentalRef(sym, pos)
        checkPreviewFeatureRef(sym, pos)

    private[CrossVersionChecks] def checkExperimentalRef(sym: Symbol, pos: SrcPos)(using Context): Unit =
        """ Check that a reference to an experimental definition with symbol `sym` is only
            used in an experimental scope
        """
        if sym.isExperimental and not ctx.owner.isInExperimentalScope:
            Feature.checkExperimentalDef(sym, pos)

    private[CrossVersionChecks] def checkPreviewFeatureRef(sym: Symbol, pos: SrcPos)(using Context): Unit =
        """ Check that a reference to a preview definition with symbol `sym` is only
            used in a preview mode.
        """
        if sym.isPreview and not ctx.owner.isInPreviewScope: Feature.checkPreviewDef(sym, pos)

    private[CrossVersionChecks] def checkDeprecatedRef(sym: Symbol, pos: SrcPos)(using Context): Unit =
        """ If @deprecated is present, and the point of reference is not enclosed
            in either a deprecated member or a scala bridge method, issue a warning.

            Also check for deprecation of the companion class for synthetic methods in the companion module.
        """
        def warn(annotee: Symbol, annot: Annotation) =
            message = annot.argumentConstantString(0).filter(not _.isEmpty).map(": " + _).getOrElse("")
            since = annot.argumentConstantString(1).filter(not _.isEmpty).map(" since " + _).getOrElse("")
            composed = em"{annotee.showLocated} is deprecated{since}{message}"
            report.deprecationWarning(composed, pos, origin = annotee.showFullName)

        match sym.getAnnotation(defn.DeprecatedAnnot):
        case Some(annot): if not skipDeprecation(sym): warn(sym, annot)
        case _:
            if sym.isAllOf(SyntheticMethod):
                companion = sym.owner.companionClass
                if companion.`is`(CaseClass):
                    for annot in companion.getAnnotation(defn.DeprecatedAnnot):
                        if not skipDeprecation(sym): warn(companion, annot)

    def skipDeprecation(sym: Symbol)(using Context): Boolean =
        """ Decide whether the deprecation of `sym` should be ignored in this context.

            The warning is skipped if any symbol in the context owner chain is deprecated,
            that is, an enclosing scope is associated with a deprecated symbol.

            Further exclusions are needed for enums and case classes,
            since they typically need to refer to deprecated members
            even if the enclosing enum or case class is not deprecated.

            If and only if `sym` is an enum case, the warning is skipped
            if an enclosing scope is either a module that declares `sym`,
            or the companion class of the module that declares `sym`.

            For a deprecated case class or case class element,
            the warning is skipped for synthetic sites where the enclosing
            class (or its companion) is either the deprecated case class
            or the case class of the deprecated element.
        """
        # is the owner an enum or its companion and also the owner of sym
        def isEnumOwner(owner: Symbol)(using Context) =
            # pre: sym is an enumcase
            if owner.isEnumClass: owner.companionClass `eq` sym.owner
            else if owner.`is`(ModuleClass) and owner.companionClass.isEnumClass: owner `eq` sym.owner
            else: False

        def isDeprecatedOrEnum(owner: Symbol)(using Context) =
            # pre: sym is an enumcase
            owner.isDeprecated or isEnumOwner(owner)

        def siteIsEnclosedByDeprecatedElement =
            ctx.owner.ownersIterator.exists(if sym.isEnumCase: isDeprecatedOrEnum else: _.isDeprecated)

        def siteIsSyntheticCaseClassMember =
            owner = ctx.owner

            def symIsCaseOrMember =
                enclosing = owner.enclosingClass
                companion = enclosing.companionClass
                # deprecated sym is either enclosing case class or a sibling member
                def checkSym(k: Symbol) = sym == k or sym.owner == k
                (enclosing.`is`(CaseClass) or companion.`is`(CaseClass))
                and (checkSym(enclosing) or checkSym(companion))

            owner.`is`(Synthetic) and symIsCaseOrMember

        siteIsSyntheticCaseClassMember or siteIsEnclosedByDeprecatedElement
    end skipDeprecation
