# package dotty.tools
# package dotc
# package config
from .core import *
from .Contexts import *
from .Symbols import *
from .Names import *
from .StdNames import nme
from .Decorators import *
from .util import SrcPos, NoSourcePosition
from .SourceVersion import *
from .reporting import Message
from .NameKinds import QualifiedName
from .Annotations import ExperimentalAnnotation
from .Annotations import PreviewAnnotation
from .Settings.Setting import ChoiceWithHelp
from .ast import untpd

object Feature:
    def experimental(str: PreName): TermName = QualifiedName(nme.experimental, str.toTermName)
    private def deprecated(str: PreName): TermName = QualifiedName(nme.deprecated, str.toTermName)
    private val namedTypeArguments = experimental("namedTypeArguments")
    private val genericNumberLiterals = experimental("genericNumberLiterals")
    val scala2macros = experimental("macros")
    val dependent = experimental("dependent")
    val erasedDefinitions = experimental("erasedDefinitions")
    val strictEqualityPatternMatching = experimental("strictEqualityPatternMatching")
    val relaxedNullChecks = experimental("relaxedNullChecks")
    val symbolLiterals = deprecated("symbolLiterals")
    val saferExceptions = experimental("saferExceptions")
    val pureFunctions = experimental("pureFunctions")
    val captureChecking = experimental("captureChecking")
    val separationChecking = experimental("separationChecking")
    val modularity = experimental("modularity")
    val quotedPatternsWithPolymorphicFunctions = experimental("quotedPatternsWithPolymorphicFunctions")
    val multiSpreads = experimental("multiSpreads")
    val subCases = experimental("subCases")
    val relaxedLambdaSyntax = experimental("relaxedLambdaSyntax")
    val safe = experimental("safe")
    val dedentedStringLiterals = experimental("dedentedStringLiterals")
    val magic = experimental("magic")
    val inlineTraits = experimental("inlineTraits")
    val specializedTraits = experimental("specializedTraits")
    val methodBlockEndMarkers = experimental("methodBlockEndMarkers")
    val nonViralExperimentalFeatures: Set[TermName] = Set(captureChecking, separationChecking, safe)

    def experimentalAutoEnableFeatures(using Context): List[TermName] =
        """ Experimental language imports that imply that the importing unit
            is experimental.
        """
        defn.languageExperimentalFeatures.map(sym => experimental(sym.name)).filterNot:
            nonViralExperimentalFeatures.contains(_)

    val values =
        List(
            (nme.help, "Display all available features"),
            (nme.noAutoTupling, "Disable automatic tupling"),
            (nme.dynamics, "Allow direct or indirect subclasses of scala.Dynamic"),
            (nme.unsafeNulls, "Enable unsafe nulls for explicit nulls"),
            (nme.postfixOps, "Allow postfix operators (not recommended)"),
            (nme.strictEquality, "Enable strict equality (disable canEqualAny)"),
            (nme.implicitConversions, "Allow implicit conversions without warnings"),
            (nme.adhocExtensions, "Allow ad-hoc extension methods"),
            (namedTypeArguments, "Allow named type arguments"),
            (genericNumberLiterals, "Allow generic number literals"),
            (scala2macros, "Allow Scala 2 macros"),
            (dependent, "Allow dependent method types"),
            (erasedDefinitions, "Allow erased definitions"),
            (relaxedNullChecks, "Allow comparisons with null under strictEquality (SIP-79)"),
            (strictEqualityPatternMatching, "relaxed CanEqual checks for ADT pattern matching"),
            (symbolLiterals, "Allow symbol literals"),
            (saferExceptions, "Enable safer exceptions"),
            (pureFunctions, "Enable pure functions for capture checking"),
            (captureChecking, "Enable experimental capture checking"),
            (separationChecking, "Enable experimental separation checking (implies captureChecking)"),
            (modularity, "Enable experimental modularity features"),
            (multiSpreads, "Enable experimental varargs with multi-spreads"),
            (subCases, "Enable experimental match expressions with sub-cases"),
            (relaxedLambdaSyntax, "Enable experimental relaxed lambda syntax"),
            (safe, "Require safe mode"),
            (dedentedStringLiterals, "Enable experimental dedented string literals"),
            (magic, "Enable extensions for working with coding agents"),
            (inlineTraits, "Allow inline traits"),
            (specializedTraits, "Allow specialized traits"),
            (methodBlockEndMarkers, "Enable experimental end markers for method blocks")
        )

    val deprecatedFeatures: List[(TermName, String)] =
        """ Features that are now standard; the language import / -language choice is
            still accepted but deprecated and has no effect. name -> deprecation message.
        """
        List(
            (strictEqualityPatternMatching, "`strictEqualityPatternMatching` is now standard, no language import is needed"),
            (experimental("fewerBraces"), "`fewerBraces` is now standard, no language import is needed"),
            (experimental("relaxedExtensionImports"), "`experimental.relaxedExtensionImports` is now standard, no language import is needed"),
            (experimental("clauseInterleaving"), "`clauseInterleaving` is now standard, no language import is needed"),
            (experimental("betterMatchTypeExtractors"), "`experimental.betterMatchTypeExtractors` is now standard, no language import is needed"),
            (experimental("namedTuples"), "`experimental.namedTuples` is now standard, no language import is needed"),
            (experimental("betterFors"), "`experimental.betterFors` is now standard, no language import is needed"),
            (experimental("into"), "`experimental.into` is now standard, no language import is needed"),
            (experimental("packageObjectValues"), "The `experimental.packageObjectValues` language import is no longer needed; the feature is now in preview and can be enabled with the -preview flag"),
            (experimental("relaxedLambdaSyntax"), "The `experimental.relaxedLambdaSyntax` language import is no longer needed; the feature is now in preview and can be enabled with the -preview flag")
        )

    def deprecatedSettingFeatures(using Context): List[(TermName, String)] =
        """ Deprecated features that were enabled via the -language command-line setting."""
        deprecatedFeatures.filter((n, _) => enabledBySetting(n))

    def checkDeprecatedSettingFeatures(using Context): Unit =
        """ Emit a deprecation warning for each deprecated feature enabled via -language."""
        for (name, msg) in deprecatedSettingFeatures:
            report.deprecationWarning(em"Option -language:{name} is deprecated: {msg}", NoSourcePosition)

    def warnDeprecatedLanguageImports(prefix: TermName, selectors: List[untpd.ImportSelector])(using Context): Unit =
        """ Warn when a deprecated language feature is imported."""
        for sel in selectors:
            if not sel.isWildcard and not sel.isUnimport:
                feature = QualifiedName(prefix, sel.name)
                deprecatedFeatures.collectFirst:
                    case (`feature`, msg): report.deprecationWarning(em"{msg}", sel.srcPos)

    # legacy language features from Scala 2 that are no longer supported.
    val legacyFeatures = List("higherKinds", "existentials", "reflectiveCalls")

    private def enabledLanguageFeaturesBySetting(using Context): List[String] =
        ctx.settings.language.value.asInstanceOf

    def enabledBySetting(feature: TermName)(using Context): Boolean =
        """ Is `feature` enabled by by a command-line setting? The enabling setting is

                 -language:<prefix>feature

            where <prefix> is the fully qualified name of `owner`, followed by a ".",
            but subtracting the prefix `scala.language.` at the front.
        """
        enabledLanguageFeaturesBySetting.contains(feature.toString)

    def enabledByImport(feature: TermName)(using Context): Boolean =
        """ Is `feature` enabled by by an import? This is the case if the feature
            is imported by a named import

                 import owner.feature

            and there is no visible nested import that excludes the feature, as in

                 import owner.{ feature => _ }
        """
        #atPhase(typerPhase) {
        info = ctx.importInfo
        info != None and info.featureImported(feature)

    #}

    def enabled(feature: TermName)(using Context): Boolean =
        """ Is `feature` enabled by either a command line setting or an import?
            @param  feature   The name of the feature
            @param  owner     The prefix symbol (nested in `scala.language`) where the
                              feature is defined.
        """
        enabledBySetting(feature) or enabledByImport(feature)

    def autoTuplingEnabled(using Context): Boolean = not enabled(nme.noAutoTupling)
    """ Is auto-tupling enabled?"""

    def dynamicsEnabled(using Context): Boolean = enabled(nme.dynamics)
    def dependentEnabled(using Context) = enabled(dependent)
    def namedTypeArgsEnabled(using Context) = enabled(namedTypeArguments)

    def genericNumberLiteralsEnabled(using Context) =
        ctx.compilationUnit.isMagic or enabled(genericNumberLiterals)

    def scala2ExperimentalMacroEnabled(using Context) = enabled(scala2macros)

    def quotedPatternsWithPolymorphicFunctionsEnabled(using Context) =
        enabled(quotedPatternsWithPolymorphicFunctions)

    def inlineTraitsEnabled(using Context) =
        enabledBySetting(inlineTraits) or enabledBySetting(specializedTraits)
        or ctx.compilationUnit.knowsInlineTraits

    def pureFunsEnabled(using Context) =
        """ Is pureFunctions enabled for this compilation unit?"""
        enabledBySetting(pureFunctions) or ctx.compilationUnit.knowsPureFuns or ccEnabled

    def ccEnabledBySetting(using Context): Boolean =
        """ Is capture checking enabled by a command-line setting?"""
        enabledBySetting(captureChecking) or enabledBySetting(separationChecking) or enabledBySetting(safe)

    def ccEnabled(using Context) =
        """ Is capture checking enabled for this compilation unit?"""
        ccEnabledBySetting or ctx.originalCompilationUnit.needsCaptureChecking

    def adhocExtensionsEnabled(using Context) =
        """ Is `adhocExtensions` enabled by a setting or by a language import in the
            current compilation unit? Used for checks after typer, where imports are
            no longer known.
        """
        enabledBySetting(nme.adhocExtensions) or ctx.originalCompilationUnit.adhocExtensions

    def sepChecksEnabled(using Context) =
        """ Is separation checking enabled for this compilation unit?"""
        enabledBySetting(separationChecking) or ctx.originalCompilationUnit.needsSeparationChecking

    def safeEnabled(using Context) =
        """ Is safe mode set for this compilation unit?"""
        enabledBySetting(safe) or ctx.originalCompilationUnit.safeMode

    def magicEnabled(using Context) =
        """ Is magic enabled for this compilation unit?"""
        enabledBySetting(magic) or ctx.originalCompilationUnit.magic

    def inlineTraitsEnabledSomewhere(using Context) =
        """ Are inline traits enabled for this compilation unit"""
        enabledBySetting(inlineTraits) or enabledBySetting(specializedTraits)
        or ctx.run != None and ctx.run.nn.inlineTraitsImportEncountered

    def pureFunsEnabledSomewhere(using Context) =
        """ Is pureFunctions enabled for any of the currently compiled compilation units?"""
        enabledBySetting(pureFunctions) or ctx.run != None and ctx.run.nn.pureFunsImportEncountered
        or ccEnabledSomewhere

    def ccEnabledSomewhere(using Context) =
        """ Is captureChecking enabled for any of the currently compiled compilation units?"""
        if ctx.run != None: ctx.run.nn.ccEnabledSomewhere else: ccEnabled

    def sourceVersionSetting(using Context): SourceVersion =
        SourceVersion.valueOf(ctx.settings.source.value)

    def sourceVersion(using Context): SourceVersion =
        match ctx.compilationUnit.sourceVersion:
        case Some(v): v
        case none: sourceVersionSetting

    #[ Should we behave as scala 2? ]#
    def shouldBehaveAsScala2(using Context): Boolean = sourceVersion.isScala2
    def migrateTo3(using Context): Boolean = sourceVersion == `3.0-migration`

    def warnOnMigration(msg: Message, pos: SrcPos, version: SourceVersion)(using Context): Boolean =
        """ If current source migrates to `version`, issue given warning message
            and return `true`, otherwise return `false`.
        """
        if sourceVersion.isMigrating and sourceVersion.stable == version or (version == `3.0` or version == `3.1`) and migrateTo3:
            report.migrationWarning(msg, pos)
            True
        else: False

    def checkExperimentalFeature(which: String, srcPos: SrcPos, note: => String = "")(using Context) =
        if not isExperimentalEnabled: report.error(experimentalUseSite(which) + note, srcPos)

    private def ccException(sym: Symbol)(using Context): Boolean =
        ccEnabledSomewhere
        and (defn.ccExperimental.contains(sym) or sym.exists and defn.ccExperimental.contains(sym.owner))

    def checkExperimentalDef(sym: Symbol, srcPos: SrcPos)(using Context) =
        experimentalSym =
            if sym.hasAnnotation(defn.ExperimentalAnnot): sym
            else if sym.owner.hasAnnotation(defn.ExperimentalAnnot): sym.owner
            else: NoSymbol

        if not isExperimentalEnabled and not ccException(experimentalSym):
            msg =
                experimentalSym.getAnnotation(defn.ExperimentalAnnot).map:
                    case ExperimentalAnnotation(msg) if msg.nonEmpty: s": {msg}"
                    case _: ""
                .getOrElse("")

            markedExperimental =
                if experimentalSym.exists: i"{experimentalSym} is marked @experimental{msg}"
                else: i"{sym} inherits @experimental{msg}"

            report.error(markedExperimental + "\n\n" + experimentalUseSite("definition"), srcPos)

    private def experimentalUseSite(which: String): String =
        s"Experimental {which} may only be used under experimental mode:\n       |  1. in a definition marked as @experimental, or\n       |  2. an experimental feature is imported at the package level, or\n       |  3. compiling with the -experimental compiler flag.\n       |".stripMargin

    def isExperimentalEnabled(using Context): Boolean =
        ctx.settings.experimental.value or ctx.compilationUnit.isMagic
        or experimentalAutoEnableFeatures.exists(enabled)

    def experimentalEnabledByLanguageSetting(using Context): Option[TermName] =
        experimentalAutoEnableFeatures.find(enabledBySetting)

    def isExperimentalEnabledByImport(using Context): Boolean =
        experimentalAutoEnableFeatures.exists(enabledByImport)

    val globalLanguageImports: Set[TermName] =
        """ Global language imports that affect parsing and must be handled specially.
            These need per-compilation-unit flags (set in `handleGlobalLanguageImport`)
            and also require propagation to rootCtx in the REPL and hoisting in the
            snippet compiler so they take effect across inputs (i16250).
        """
        Set(pureFunctions, captureChecking, separationChecking, safe, inlineTraits, nme.adhocExtensions)

    def featureName(prefix: TermName, imported: Name): TermName =
        """ The name of the feature imported by `import language.<prefix>.<imported>`
            where `prefix` may be empty.
        """
        if prefix.isEmpty: imported.asTermName else: QualifiedName(prefix, imported.asTermName)

    def handleGlobalLanguageImport(prefix: TermName, imported: Name)(using Context): Boolean =
        """ Handle a global language import `import language.<prefix>.<imported>`.
            Sets the compilation unit's and current run's fields accordingly.
            @return true iff the import was handled
        """
        match featureName(prefix, imported):
        case `pureFunctions`:
            ctx.compilationUnit.knowsPureFuns := True
            if ctx.run != None: ctx.run.nn.pureFunsImportEncountered := True
            True
        case `captureChecking`:
            ctx.compilationUnit.needsCaptureChecking := True
            if ctx.run != None: ctx.run.nn.ccEnabledSomewhere := True
            True
        case `separationChecking`:
            ctx.compilationUnit.needsCaptureChecking := True
            ctx.compilationUnit.needsSeparationChecking := True
            if ctx.run != None: ctx.run.nn.ccEnabledSomewhere := True
            True
        case `safe`:
            ctx.compilationUnit.needsCaptureChecking := True
            ctx.compilationUnit.safeMode := True
            if ctx.run != None: ctx.run.nn.ccEnabledSomewhere := True
            True
        case `magic`:
            ctx.compilationUnit.magic := True
            True
        case `inlineTraits`:
            ctx.compilationUnit.knowsInlineTraits := True
            if ctx.run != None: ctx.run.nn.inlineTraitsImportEncountered := True
            True
        case nme.adhocExtensions:
            ctx.compilationUnit.adhocExtensions := True
            True
        case _: False

    def isPreviewEnabled(using Context): Boolean = ctx.settings.preview.value

    def checkPreviewFeature(which: String, srcPos: SrcPos, note: => String = "")(using Context) =
        if not isPreviewEnabled: report.error(previewUseSite(which) + note, srcPos)

    def checkPreviewDef(sym: Symbol, srcPos: SrcPos)(using Context) =
        if not isPreviewEnabled:
            previewSym =
                if sym.hasAnnotation(defn.PreviewAnnot): sym
                else if sym.owner.hasAnnotation(defn.PreviewAnnot): sym.owner
                else: NoSymbol

            msg =
                previewSym.getAnnotation(defn.PreviewAnnot).collectFirst:
                    case PreviewAnnotation(msg) if msg.nonEmpty: s": {msg}"
                .getOrElse("")

            markedPreview =
                if previewSym.exists: i"{previewSym} is marked @preview{msg}" else: i"{sym} inherits @preview{msg}"

            report.error(i"{markedPreview}\n\n{previewUseSite("definition")}", srcPos)

    private def previewUseSite(which: String): String =
        s"Preview {which} may only be used when compiling with the `-preview` compiler flag"
end Feature
