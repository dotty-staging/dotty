# package dotty.tools
# package dotc
# package util
from .dotty.tools.io import *
from .Spans import *
from .core.Contexts import *
from .core.Decorators import *
from scala.io import Codec
from .Chars import *
from scala.annotation.internal import sharable
from scala.collection.mutable import ArrayBuilder
from scala.compiletime import uninitialized
from .dotty.tools.dotc.util.chaining import *
from java.io.File import separator
from java.net import URI
from java.nio.charset import StandardCharsets
from java.nio.file import FileSystemException, Paths
from java.util import Optional
from scala.annotation import threadUnsafe

@sharable object NoSource extends SourceFile(None, new VirtualFile("_root_", Array.emptyByteArray), Codec.UTF8):
    override def exists: Boolean = False
    override def atSpan(span: Span): SourcePosition = NoSourcePosition
