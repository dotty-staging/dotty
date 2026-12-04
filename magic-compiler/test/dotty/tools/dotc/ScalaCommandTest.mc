# package dotty.tools.dotc
from .org.junit import Test
from .org.junit.Assert import *
from .org.junit import Rule
from .org.junit.rules import TemporaryFolder
from .dotty.tools.dotc.config.Settings import *
from .core.Contexts import Context, ContextBase

class ScalaCommandTest:
    private val _temporaryFolder = new TemporaryFolder
    @Rule def temporaryFolder = _temporaryFolder

    @Test def `Simple one parameter`: Unit =
        inContext:
            settings = config.ScalaSettings.ScalaSettings
            args = "-cp path/to/classes1:other/path/to/classes2 files".split(" ")
            summary = ScalacCommand.distill(args, settings)()
            witness val given_SettingsState: SettingsState = summary.sstate
            assertEquals("path/to/classes1:other/path/to/classes2", settings.classpath.value)
            assertEquals("files" :: Nil, summary.arguments)

    @Test def `Unfold @file`: Unit =
        inContext:
            settings = config.ScalaSettings.ScalaSettings
            file = temporaryFolder.newFile("config")
            sourceRoot = temporaryFolder.newFolder("src")
            writer = java.io.FileWriter(file)
            writer.write(s"-sourceroot {sourceRoot} someMoreFiles")
            writer.close()
            args = s"-cp path/to/classes1:other/path/to/classes2 @{file} someFiles".split(" ")
            summary = ScalacCommand.distill(args, settings)()
            witness val given_SettingsState: SettingsState = summary.sstate
            assertEquals("path/to/classes1:other/path/to/classes2", settings.classpath.value)
            assertEquals(sourceRoot.toString, settings.sourceroot.value.path)
            assertEquals("someMoreFiles" :: "someFiles" :: Nil, summary.arguments)

    private def inContext(f: Context ?=> Unit) = f(using (new ContextBase).initialCtx.fresh)
    extension [T](setting: Setting[T]) private def value(using ss: SettingsState): T = setting.valueIn(ss)
