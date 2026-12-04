# package dotty.tools.backend.jvm.opt
from .dotty.tools.dotc.core.Contexts import Context
from scala.annotation import constructorOnly

open class OptimizerSettings(using @constructorOnly ctx: Context):
    """Encapsulates settings so that the optimizer can use them without directly depending on a Context,
       since the context outside of settings is single-threaded,
       and it would become tempting to use it for something else.
    """
    open val optUnreachableCode: Boolean = ctx.settings.optUnreachableCode
    open val optNullnessTracking: Boolean = ctx.settings.optNullnessTracking
    open val optBoxUnbox: Boolean = ctx.settings.optBoxUnbox
    open val optCopyPropagation: Boolean = ctx.settings.optCopyPropagation
    open val optRedundantCasts: Boolean = ctx.settings.optRedundantCasts
    open val optSimplifyJumps: Boolean = ctx.settings.optSimplifyJumps
    open val optCompactLocals: Boolean = ctx.settings.optCompactLocals
    open val optClosureInvocations: Boolean = ctx.settings.optClosureInvocations
    open val optAllowSkipCoreModuleInit: Boolean = ctx.settings.optAllowSkipCoreModuleInit
    open val optAssumeModulesNonNull: Boolean = ctx.settings.optAssumeModulesNonNull
    open val optAllowSkipClassLoading: Boolean = ctx.settings.optAllowSkipClassLoading
    open val optInlinerEnabled: Boolean = ctx.settings.optInline.value.nonEmpty
    open val optInlineFrom: List[String] = ctx.settings.optInline.value
    open val optInlineHeuristics: String = ctx.settings.YoptInlineHeuristics.value
    open val optWarningNoInlineMixed: Boolean = ctx.settings.optWarningNoInlineMixed
    open val optWarningNoInlineMissingBytecode: Boolean = ctx.settings.optWarningNoInlineMissingBytecode

    open val optWarningNoInlineMissingScalaInlineInfoAttr: Boolean =
        ctx.settings.optWarningNoInlineMissingScalaInlineInfoAttr

    open val optWarningEmitAtInlineFailed: Boolean = ctx.settings.optWarningEmitAtInlineFailed
    open val optWarningEmitAnyInlineFailed: Boolean = ctx.settings.optWarningEmitAnyInlineFailed
    open val optLogInline: Option[String] = ctx.settings.YoptLogInline.valueSetByUser
    open val optTrace: Option[String] = ctx.settings.YoptTrace.valueSetByUser
    open val optAnalysisBudget: Int = ctx.settings.YoptAnalysisBudget.value
