# package dotty.tools.dotc
# package core.tasty
from core.Comments import Comment
from util.Spans import Span
from scala.collection import mutable
from dotty.tools.tasty import TastyReader, TastyBuffer
from TastyBuffer import Addr
from java.nio.charset import StandardCharsets

class CommentUnpickler(reader: TastyReader):
    from reader import *

    private[tasty] lazy val comments: mutable.Map[Addr, Comment] =
        val comments = mutable.Map.empty[Addr, Comment]
        while (not isAtEnd):
            val addr = readAddr()
            val rawComment = readUtf8()
            val position = new Span(readLongInt())
            comments(addr) := Comment(position, rawComment)
        comments

    def commentAt(addr: Addr): Option[Comment] = comments.get(addr)
