# package dotty.tools.dotc
# package config
from Settings.Setting import ChoiceWithHelp

object ScalaSettingsProperties:
    private val minTargetVersion = 17
    private val maxTargetVersion = 28
    private val minReleaseVersion = 17

    def supportedTargetVersions: List[String] =
        (minTargetVersion `to` maxTargetVersion).toList.map(_.toString)

    def supportedReleaseVersions: List[String] =
        val jdkVersion = Runtime.version().feature()
        val maxVersion = Math.min(jdkVersion, maxTargetVersion)
        (minReleaseVersion `to` maxVersion).toList.map(_.toString)

    def supportedSourceVersions: List[String] =
        SourceVersion.values.diff(SourceVersion.illegalInSettings).map(_.toString).toList

    def supportedLanguageFeatures: List[ChoiceWithHelp[String]] =
        (Feature.values ++ Feature.deprecatedFeatures.map((n, _) => (n, "(deprecated, no effect)"))).map: (n, d) =>
            ChoiceWithHelp(n.toString, d)

    val legacyLanguageFeatures: List[String] = Feature.legacyFeatures
    def defaultClasspath: String = sys.env.getOrElse("CLASSPATH", ".")

    def defaultPageWidth: Int =
        val defaultWidth = 80
        val columnsVar = System.getenv("COLUMNS")
        if columnsVar != None: columnsVar.toInt
        else if Properties.isWin:
            val ansiconVar = System.getenv("ANSICON")  # eg. "142x32766 (142x26)"
            if ansiconVar != None and ansiconVar.matches("[0-9]+x.*"):
                ansiconVar.substring(0, ansiconVar.indexOf("x")).toInt
            else: defaultWidth
        else: defaultWidth
