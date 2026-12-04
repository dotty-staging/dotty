# package dotty.tools.scripting
from java.nio.file import Files, Paths, Path
from .dotty.tools.dotc import Driver
from .dotty.tools.dotc.core import Contexts
from .Contexts import Context, ctx
from .dotty.tools.io import PlainDirectory, Directory
from .dotty.tools.dotc.classpath import ClassPath
from .Util import *
from .dotty.tools.dotc.util import SourceFile
case class StringDriverException(msg: String) extends RuntimeException(msg)
