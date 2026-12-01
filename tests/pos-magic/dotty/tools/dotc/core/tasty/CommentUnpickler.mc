# package dotty.tools.dotc
# package core.tasty
from .core.Comments import Comment
from .util.Spans import Span
from scala.collection import mutable
from .dotty.tools.tasty import TastyReader, TastyBuffer
from .TastyBuffer import Addr
from java.nio.charset import StandardCharsets

open class CommentUnpickler(reader: TastyReader):
    from .reader import *

    private[tasty] open lazy val comments: mutable.Map[Addr, Comment] =
        comments = mutable.Map.empty[Addr, Comment]
        while (not isAtEnd):
            addr = readAddr()
            rawComment = readUtf8()
            position = new Span(readLongInt())
            comments(addr) := Comment(position, rawComment)
        comments

    open def commentAt(addr: Addr): Option[Comment] = comments.get(addr)
