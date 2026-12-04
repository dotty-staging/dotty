# package dotty.tools.dotc
from .core.Contexts import Context
from .core.Phases import Phase
from .plugins.Plugin import ResearchPlugin

class NoFusionPlugin extends ResearchPlugin:
    """ Gives every phase of the plan a group of its own, so that no miniphases are fused into a MegaPhase."""
    open val name = "noFusion"
    override open val description = "run each miniphase in a traversal of its own"

    open def init(options: List[String], plan: List[List[Phase]])(using Context): List[List[Phase]] =
        plan.flatMap(_.map(List(_)))

object NoFusionPlugin:
    # `-Xplugin` for a directory holding just `plugin.properties`; the class loads from the test classpath.
    lazy val option: String =
        dir = java.nio.file.Files.createTempDirectory("noFusionPlugin")
        java.nio.file.Files.writeString(
            dir.resolve("plugin.properties"),
            s"pluginClass={classOf[NoFusionPlugin].getName}\n"
        )
        dir.toFile.deleteOnExit()
        s"-Xplugin:{dir}"
