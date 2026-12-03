# package dotty.tools.dotc
# package plugins
from .core import *
from .Contexts import *
from .Phases import *
from .dotty.tools.io import *
from .transform.MegaPhase import MiniPhase
from java.io import InputStream
from java.util import Properties
from scala.util import Failure, Success, Try
from scala.annotation import nowarn
from scala.collection import mutable
open class MissingPluginException(path: String) extends PluginLoadException(path, s"No plugin in path {path}")

object MissingPluginException:
    def apply(paths: List[Path]): MissingPluginException =
        new MissingPluginException(paths.mkString(File.pathSeparator))
