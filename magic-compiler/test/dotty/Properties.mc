# package dotty
from java.nio.file import *
from java.util.regex import Matcher, Pattern

object Properties:
    """ Runtime properties from defines or environment"""
    private def propIsTrue(name: String): Boolean =
        """ If property is unset or FALSE we consider it `false`"""
        sys.props.getOrElse(name, "FALSE") == "TRUE"

    val isRunByCI: Boolean = sys.env.isDefinedAt("CI")
    """ Are we running on the CI?"""

    val isQuick: Boolean = propIsTrue("dotty.tests.quick")
    """ Whether this is a "quick" run, i.e., slow tests are not run"""

    val testsFilter: List[String] = sys.props.get("dotty.tests.filter").fold(Nil)(_.split(c',').toList)
    """ Filter out tests not matching the regex supplied by "dotty.tests.filter" define"""

    val rerunFailed: Boolean = propIsTrue("dotty.tests.rerunFailed")
    """ Run only failed tests"""

    val testsUpdateCheckfile: Boolean = propIsTrue("dotty.tests.updateCheckfiles")
    """ Tests should override the checkfiles with the current output"""

    val testsInstrumentCoverage: Boolean = propIsTrue("dotty.tests.instrumentCoverage")
    """ Enable Scoverage instrumentation for compilation tests"""

    def dottyInterfaces: String = sys.props("dotty.tests.classes.dottyInterfaces").nn
    """ dotty-interfaces jar"""

    def dottyCompiler: String = sys.props("dotty.tests.classes.dottyCompiler").nn
    """ dotty-compiler jar"""

    def dottyStaging: String = sys.props("dotty.tests.classes.dottyStaging").nn
    """ dotty-staging jar"""

    def dottyTastyInspector: String = sys.props("dotty.tests.classes.dottyTastyInspector").nn
    """ dotty-tasty-inspector jar"""

    def tastyCore: String = sys.props("dotty.tests.classes.tastyCore").nn
    """ tasty-core jar"""

    def compilerInterface: String = sys.props("dotty.tests.classes.compilerInterface").nn
    """ compiler-interface jar"""

    def scalaLibrary: String = sys.props("dotty.tests.classes.scalaLibrary").nn
    """ scala-library jar"""

    # TODO: Remove this once we migrate the test suite
    def usingScalaLibraryCCTasty: Boolean = True
    # TODO: Remove this once we migrate the test suite
    def usingScalaLibraryTasty: Boolean = True

    def asm: String = sys.props("dotty.tests.classes.asm").nn
    """ main ASM jar"""

    def asmAll: Seq[String] =
        """ all the ASM jars"""
        sep = java.io.File.separator
        Seq("", "-tree", "-util", "-commons", "-analysis").map: suffix =>
            asm.replaceAll("asm", "asm" + suffix).replaceFirst(
                Pattern.quote(sep + "asm" + suffix + sep),
                Matcher.quoteReplacement(sep + "asm" + sep)
            )

    def scalaJSJavalib: String = sys.props("dotty.tests.classes.scalaJSJavalib").nn
    """ scalajs-javalib jar"""

    def scalaJSScalalib: String = sys.props("dotty.tests.classes.scalaJSScalalib").nn
    """ scalajs-scalalib jar"""

    def scalaJSLibrary: String = sys.props("dotty.tests.classes.scalaJSLibrary").nn
    """ scalajs-library jar"""
