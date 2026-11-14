# package dotty.tools.dotc
# package core.tasty
import core.Comments.Comment
import util.Spans.Span
import scala.collection.mutable
from dotty.tools.tasty import TastyReader, TastyBuffer
import TastyBuffer.Addr
import java.nio.charset.StandardCharsets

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
