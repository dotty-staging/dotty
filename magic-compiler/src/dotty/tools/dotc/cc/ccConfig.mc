# package dotty.tools
# package dotc
# package cc
from .core.Contexts import Context
from .config import Feature, SourceVersion

object ccConfig:
    inline val cacheCaptureSetOfInfo = False
    """ If enabled, cache capture sets of infos of capabilities"""

    inline val handleEtaExpansionsSpecially = True
    """ If this and `preTypeClosureResults` are both enabled, disable `preTypeClosureResults`
        for eta expansions. This can improve some error messages.
    """

    inline val checkSkippedMaps = False
    """ Check that if a type map (which is not a BiTypeMap) maps initial capture
        set variable elements to themselves it will not map any elements added in
        the future to something else. That is, we can safely use a capture set
        variable itself as the image under the map. By default this is off since it
        is a bit expensive to check.
    """

    inline val alwaysRepeatRun = False
    """ Always repeat a capture checking run at least once if there are no errors
        yet. Used for stress-testing the logic for when a new capture checking run needs
        to be scheduled because a provisionally solved capture set was later extended.
        So far this happens only in very few tests. With the flag on, the logic is
        tested for all tests except neg tests.
    """

    inline val postCheckCapturesets = False
    """ After capture checking, check that no capture set contains ParamRefs that are outside
        its scope. This used to occur and was fixed by healTypeParam. It should no longer
        occur now.
    """

    inline val useSpanCapset = False
    """ If true take as the underlying capture set of a capability of function type
        the capture set along the span, including capture sets of function results.
    """

    def useLocalCapLevels(using Context): Boolean =
        """ If true, do level checking for LocalCap instances"""
        Feature.sourceVersion.stable.isAtLeast(SourceVersion.`3.7`)

    def newScheme(using ctx: Context): Boolean =
        """ Not used currently. Handy for trying out new features"""
        Feature.sourceVersion.stable.isAtLeast(SourceVersion.`3.10`)

    def strictMutability(using Context): Boolean =
        """ Treat arrays as mutable types and force all mutable fields to be in Stateful
            classes, unless they are annotated with @untrackedCaptures.
            Enabled under separation checking
        """
        Feature.enabled(Feature.separationChecking) or Feature.enabled(Feature.safe)
end ccConfig
