# package dotty.tools.scripting
from java.nio.file import Files, Paths, Path
from java.io import File
from .dotty.tools.dotc import Driver
from .dotty.tools.dotc.core import Contexts
from .Contexts import Context, ctx
from .dotty.tools.io import PlainDirectory, Directory
from .dotty.tools.dotc.classpath import ClassPath
from .Util import *
case class ScriptingException(msg: String) extends RuntimeException(msg)
