# package dotty.tools.dotc
# package config
from .ScalaSettings import ScalaSettings
from .CommandLineParser import tokenize
from .Settings import *
from .dotty.tools.utils.Useables import witness *
from .dotty.tools.dotc.config.ScalaSettings.ScalaSettingCategories import *
from .dotty.tools.dotc.reporting import StoreReporter
from .core.Contexts import Context, ContextBase
from .dotty.tools.vulpix import TestConfiguration
from .org.junit import Test
from .org.junit.Assert import *
from .core.Decorators import toMessage
from .dotty.tools.io import *
from java.net import URI
from java.nio.file import Files
from scala.util import Using
from scala.io import Codec
from scala.annotation import nowarn

class ScalaSettingsTests:
    @Test def `A setting with aliases is accepted`: Unit =
        class MySettings extends SettingGroup:
            val classpath: Setting[String] =
                PathSetting(
                    RootSetting,
                    "classpath",
                    "Specify where to find user class files.",
                    ".",
                    aliases = List("--class-path", "-cp")
                )

        settings = MySettings()
        args = tokenize("-cp path/to/classes1:other/path/to/classes2")
        summary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
        res = settings.processArguments(summary, processAll = True, skipped = Nil)
        classpath = settings.classpath.valueIn(res.sstate)
        assertEquals(2, args.length)
        assertTrue(s"found warnings: {res.warnings}", res.warnings.isEmpty)
        assertTrue(s"found errors: {res.errors}", res.errors.isEmpty)
        assertTrue("wrong classpath", classpath == "path/to/classes1:other/path/to/classes2")

    @Test def `A multistring setting is multivalued`: Unit =
        class SUT extends SettingGroup:
            val language: Setting[List[String]] =
                MultiStringSetting(RootSetting, "language", "feature", "Enable one or more language features.")

        sut = SUT()
        args = tokenize("-language:implicitConversions,dynamics")
        sumy = ArgsSummary(sut.defaultState, args, errors = Nil, warnings = Nil)
        res = sut.processArguments(sumy, processAll = True, skipped = Nil)
        set = sut.language.valueIn(res.sstate)
        assertEquals(1, args.length)
        assertTrue("No warnings!", res.warnings.isEmpty)
        assertTrue("No errors!", res.errors.isEmpty)
        assertTrue("Has the feature", set.contains("implicitConversions"))
        assertTrue("Has the feature", set.contains("dynamics"))

    @Test def `t9719 Apply -language more than once`: Unit =
        class SUT extends SettingGroup:
            val language: Setting[List[String]] =
                MultiStringSetting(RootSetting, "language", "feature", "Enable one or more language features.")

        sut = SUT()
        args = tokenize("-language:implicitConversions -language:dynamics")
        sumy = ArgsSummary(sut.defaultState, args, errors = Nil, warnings = Nil)
        res = sut.processArguments(sumy, processAll = True, skipped = Nil)
        set = sut.language.valueIn(res.sstate)
        assertEquals(2, args.length)
        assertTrue("No warnings!", res.warnings.isEmpty)
        assertTrue("No errors!", res.errors.isEmpty)
        assertTrue("Has the feature", set.contains("implicitConversions"))
        assertTrue("Has the feature", set.contains("dynamics"))

    @Test def `Don't warn if multistring element is supplied multiply`: Unit =
        class SUT extends SettingGroup:
            val language: Setting[List[String]] =
                MultiStringSetting(RootSetting, "language", "feature", "Enable one or more language features.")

        sut = SUT()
        args = tokenize("-language:dynamics -language:implicitConversions -language:dynamics")
        sumy = ArgsSummary(sut.defaultState, args, errors = Nil, warnings = Nil)
        res = sut.processArguments(sumy, processAll = True, skipped = Nil)
        set = sut.language.valueIn(res.sstate)
        assertEquals(3, args.length)
        assertTrue("Mustn't warn", res.warnings.isEmpty)
        assertTrue("No errors!", res.errors.isEmpty)
        assertTrue("Has the feature", set.contains("implicitConversions"))
        assertTrue("Has the feature", set.contains("dynamics"))

    @Test def `WConf setting is parsed`: Unit =
        from .reporting import Diagnostic, NoExplanation
        from .reporting.WConf import Action
        sets = ScalaSettings
        args = List("-Wconf:cat=deprecation:s,cat=feature:e", "-Wconf:msg=a problem\\.:s")
        sumy = ArgsSummary(sets.defaultState, args, errors = Nil, warnings = Nil)
        proc = sets.processArguments(sumy, processAll = True, skipped = Nil)
        conf = sets.Wconf.valueIn(proc.sstate)
        sut = reporting.WConf.fromSettings(conf).getOrElse(???)
        msg = "There was a problem!".toMessage
        depr = new Diagnostic.DeprecationWarning(msg, util.NoSourcePosition, origin = "")
        assertEquals(Action.Silent, sut.action(depr))
        feat = new Diagnostic.FeatureWarning(msg, util.NoSourcePosition)
        assertEquals(Action.Error, sut.action(feat))
        warn = new Diagnostic.Warning(msg, util.NoSourcePosition)
        assertEquals(Action.Default, sut.action(warn))
        nowr = new Diagnostic.Warning("This is a problem.".toMessage, util.NoSourcePosition)
        assertEquals(Action.Silent, sut.action(nowr))

    @nowarn("cat=deprecation") @Test def `Deprecated options are correctly mapped to their replacements`: Unit =
        def createTestCase(oldSetting: Setting[?], newSetting: Setting[?], value: String = "") =
            (s"{oldSetting.name}{value}", newSetting)

        settings = ScalaSettings
        # Fill this with newly-deprecated options, optionally with a value:
        List[(String, Setting[?])](createTestCase(settings.YkindProjector, settings.XkindProjector, ":underscores")).map: (deprecatedArgument, newSetting) =>
            args = List(deprecatedArgument)
            argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
            conf = settings.processArguments(argSummary, processAll = True, skipped = Nil)
            assert(
                not newSetting.isDefaultIn(conf.sstate),
                s"Setting {deprecatedArgument} was not forwarded to {newSetting.name}"
            )

    @nowarn("cat=deprecation") @Test def `Deprecated options should not be set if old option was incorrect`: Unit =
        def createTestCase(oldSetting: Setting[?], newSetting: Setting[?], value: String = ":illegal") =
            (s"{oldSetting.name}:{value}", newSetting)

        settings = ScalaSettings
        # Fill this with newly-deprecated options:
        List[(String, Setting[?])](createTestCase(settings.YkindProjector, settings.XkindProjector)).map: (deprecatedArgument, newSetting) =>
            args = List(deprecatedArgument)
            argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
            conf = settings.processArguments(argSummary, processAll = True, skipped = Nil)
            assert(
                newSetting.isDefaultIn(conf.sstate),
                s"Setting {deprecatedArgument} was forwarded to {newSetting.name}, when it should be ignored because first option was erroreus"
            )

    @nowarn("cat=deprecation") @Test def `Aliases of deprecated options are correctly mapped to their replacements`: Unit =
        settings = ScalaSettings

        # Fill this with newly-deprecated options, optionally with a value:
        tests =
            List[Setting[?] *: Setting[?] *: Tuple]:
                (settings.YkindProjector, settings.XkindProjector) :* ":underscores"

        for test in tests:
            val (old: Setting[?], fwd: Setting[?]) = (test.take(2): @unchecked)
            for alias in old.allFullNames:
                assert(old.deprecationMessage != "")
                argString = if test.size > 2: s"{alias}{test(2)}" else: alias

                argSummary =
                    ArgsSummary(settings.defaultState, arguments = argString :: Nil, errors = Nil, warnings = Nil)

                conf = settings.processArguments(argSummary, processAll = True, skipped = Nil)
                def problem = s"Setting alias {argString} was not forwarded to {fwd.name}"
                assert(not fwd.isDefaultIn(conf.sstate), problem)

    @Test def `i18367 rightmost WConf flags take precedence over flags to the left`: Unit =
        from .reporting import Diagnostic
        from .reporting.WConf import Action
        sets = ScalaSettings
        args = List("-Wconf:cat=deprecation:e", "-Wconf:cat=deprecation:s")
        sumy = ArgsSummary(sets.defaultState, args, errors = Nil, warnings = Nil)
        proc = sets.processArguments(sumy, processAll = True, skipped = Nil)
        conf = sets.Wconf.valueIn(proc.sstate)
        msg = "Don't use that!".toMessage
        depr = new Diagnostic.DeprecationWarning(msg, util.NoSourcePosition, origin = "")
        sut = reporting.WConf.fromSettings(conf).getOrElse(???)
        assertEquals(Action.Silent, sut.action(depr))

    private def wconfSrcFilterTest(argsStr: String, warning: reporting.Diagnostic.Warning): Either[List[String], reporting.WConf.Action] =
        from .reporting import Diagnostic
        settings = ScalaSettings
        args = ArgsSummary(settings.defaultState, List(argsStr), errors = Nil, warnings = Nil)
        proc = settings.processArguments(args, processAll = True, skipped = Nil)
        wconfStr = settings.Wconf.valueIn(proc.sstate)
        wconf = reporting.WConf.fromSettings(wconfStr)
        wconf.map(_.action(warning))

    @Test def `WConf src filter silences warnings from a matching path for virtual file`: Unit =
        result =
            wconfSrcFilterTest(
                argsStr = "-Wconf:src=path/.*:s",
                warning = reporting.Diagnostic.Warning("A warning".toMessage, util.SourcePosition(source = util.SourceFile.virtual(new URI("file:///some/path/file.scala"), ""), span = util.Spans.Span((1: Long))))
            )

        assertEquals(result, Right(reporting.WConf.Action.Silent))

    @Test def `WConf src filter doesn't silence warnings from a non-matching path`: Unit =
        result =
            wconfSrcFilterTest(
                argsStr = "-Wconf:src=another/.*:s",
                warning = reporting.Diagnostic.Warning("A warning".toMessage, util.SourcePosition(source = util.SourceFile.virtual(new URI("file:///some/path/file.scala"), ""), span = util.Spans.Span((1: Long))))
            )

        assertEquals(Right(reporting.WConf.Action.Default), result)

    @Test def `WConf src filter silences warnings from a matching path for real file`: Unit =
        result =
            Using.resource(Files.createTempFile("myfile", ".scala").nn)(file => wconfSrcFilterTest(
                argsStr = "-Wconf:src=myfile.*?\\.scala:s",
                warning = reporting.Diagnostic.Warning("A warning".toMessage, util.SourcePosition(source = util.SourceFile(new PlainFile(Path(file)), new PlainDirectory(Directory(".")), Codec.UTF8), span = util.Spans.Span((1: Long))))
            ))(using Files.deleteIfExists(_))

        assertEquals(result, Right(reporting.WConf.Action.Silent))

    @Test def `WConf src filter doesn't silence warnings from a non-matching path for real file`: Unit =
        result =
            Using.resource(Files.createTempFile("myfile", ".scala").nn)(file => wconfSrcFilterTest(
                argsStr = "-Wconf:src=another.*?\\.scala:s",
                warning = reporting.Diagnostic.Warning("A warning".toMessage, util.SourcePosition(source = util.SourceFile(new PlainFile(Path(file)), new PlainDirectory(Directory(".")), Codec.UTF8), span = util.Spans.Span((1: Long))))
            ))(using Files.deleteIfExists(_))

        assertEquals(Right(reporting.WConf.Action.Default), result)

    @Test def `WConf src filter reports an error on an invalid regex`: Unit =
        result =
            wconfSrcFilterTest(
                argsStr = "-Wconf:src=\\:s",
                warning = reporting.Diagnostic.Warning("A warning".toMessage, util.SourcePosition(source = util.SourceFile.virtual(new URI("file:///some/path/file.scala"), ""), span = util.Spans.Span((1: Long))))
            )

        assertTrue:
            result.left.exists: errors =>
                errors.sizeIs == 1 and errors.headOption.exists(_.startsWith("invalid pattern"))

    @Test def `WConf src filter can be mixed with other filters with rightmost taking precedence`: Unit =
        result =
            wconfSrcFilterTest(
                argsStr = "-Wconf:src=.*:s,cat=deprecation:e",
                warning = reporting.Diagnostic.DeprecationWarning("A warning".toMessage, util.SourcePosition(source = util.SourceFile.virtual(new URI("file:///some/path/file.scala"), ""), span = util.Spans.Span((1: Long))), origin = "")
            )

        assertEquals(result, Right(reporting.WConf.Action.Error))

    @Test def `illegal source versions are not accepted when parsing the settings`: Unit =
        for source in SourceVersion.illegalInSettings:
            settings = ScalaSettings
            result = settings.processArguments(List("-source", source.toString()), True)
            assertEquals(0, result.warnings.length)
            assertEquals(1, result.errors.length)

    @Test def `deprecated aliases warn`: Unit =
        settings = ScalaSettings
        args = "-Xfatal-warnings" :: "-Xprint" :: "typer" :: Nil
        result = settings.processArguments(args, processAll = True)
        assertEquals(2, result.warnings.length)
        assertEquals(
            "Option -Xfatal-warnings is a deprecated alias: use -Werror instead",
            result.warnings.head
        )
        assertEquals(0, result.errors.length)

    private def deprecatedLanguageSettingWarnings(deprecation: Boolean): (Int, List[String]) =
        rep = new StoreReporter

        base =
            new ContextBase:
                pass

        witness val given_Context: Context =
            base.initialCtx.fresh.setReporter(rep).setSetting(ScalaSettings.classpath, TestConfiguration.basicClasspath).setSetting(ScalaSettings.language, List("experimental.strictEqualityPatternMatching").asInstanceOf).setSetting(
                ScalaSettings.deprecation,
                deprecation
            )

        base.initialize()(using summon[Context])
        Feature.checkDeprecatedSettingFeatures
        (rep.warningCount, rep.removeBufferedMessages.map(_.message))

    @Test def `deprecated -language features warn with option name when -deprecation is on`: Unit =
        val (count, messages) = deprecatedLanguageSettingWarnings(deprecation = True)
        assertEquals(1, count)
        assertEquals(
            "Option -language:experimental.strictEqualityPatternMatching is deprecated: `strictEqualityPatternMatching` is now standard, no language import is needed",
            messages.head
        )

    @Test def `deprecated -language features are summarized when -deprecation is off`: Unit =
        val (count, _) = deprecatedLanguageSettingWarnings(deprecation = False)
        assertEquals(0, count)

    @Test def `deprecated -language fewerBraces warns with option name when -deprecation is on`: Unit =
        rep = new StoreReporter

        base =
            new ContextBase:
                pass

        witness val given_Context: Context =
            base.initialCtx.fresh.setReporter(rep).setSetting(ScalaSettings.classpath, TestConfiguration.basicClasspath).setSetting(ScalaSettings.language, List("experimental.fewerBraces").asInstanceOf).setSetting(
                ScalaSettings.deprecation,
                True
            )

        base.initialize()(using summon[Context])
        Feature.checkDeprecatedSettingFeatures
        assertEquals(1, rep.warningCount)
        assertEquals(
            "Option -language:experimental.fewerBraces is deprecated: `fewerBraces` is now standard, no language import is needed",
            rep.removeBufferedMessages.head.message
        )

    # see sbt-test/pipelining/pipelining-test/test
    @Test def `-Xearly-tasty-output preferPrevious does not warn on change of value`: Unit =
        settings = ScalaSettings

        conf =
            Using.resource(Files.createTempDirectory("testDir")): dir =>
                args = List("-Ypickle-write", s"{dir}/foo.jar", "-Ypickle-write", s"{dir}/bar.jar")
                argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
                settings.processArguments(argSummary, processAll = True, skipped = Nil)

        assert(conf.warnings.isEmpty, s"WARN: {conf.warnings}")
        assert(conf.errors.isEmpty, s"ERROR: {conf.errors}")

    @Test def `-Xjava-tasty preferPrevious warns on change of value`: Unit =
        settings = ScalaSettings
        args = List("-Xjava-tasty", "-Xjava-tasty:false")
        argSummary = ArgsSummary(settings.defaultState, args, errors = Nil, warnings = Nil)
        conf = settings.processArguments(argSummary, processAll = True, skipped = Nil)
        assertEquals(s"Warnings [{conf.warnings}]", 1, conf.warnings.size)
        assertEquals("Ignoring conflicting value for Boolean flag -Xjava-tasty", conf.warnings.head)
        assert(conf.errors.isEmpty, s"ERROR: {conf.errors}")
end ScalaSettingsTests
