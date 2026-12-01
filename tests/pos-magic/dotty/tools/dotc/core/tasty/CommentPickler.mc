# package dotty.tools.dotc.core.tasty
from .dotty.tools.dotc.ast import tpd, untpd
from .dotty.tools.dotc.core.Comments import Comment
from .dotty.tools.tasty import TastyBuffer
from .TastyBuffer import Addr, NoAddr
from .dotty.tools.tasty.TastyFormat import CommentsSection
from java.nio.charset import StandardCharsets

object CommentPickler:
    def pickleComments(pickler: TastyPickler, addrOfTree: PositionPickler.TreeToAddr, docString: untpd.MemberDef => Option[Comment], root: tpd.Tree, buf: TastyBuffer = new TastyBuffer(5000)): Unit =
        pickler.newSection(CommentsSection, buf)

        def pickleComment(addr: Addr, comment: Comment): Unit =
            if addr != NoAddr:
                buf.writeAddr(addr)
                buf.writeUtf8(comment.raw)
                buf.writeLongInt(comment.span.coords)

        def traverse(x: Any): Unit =
            match x:
            case (x: untpd.Tree @unchecked):
                match x:
                case (x: tpd.MemberDef @unchecked):
                    #[ at this point all MemberDefs are t(y)p(e)d. ]# for comment in docString(x): pickleComment(addrOfTree(x), comment)
                case _: ()
                limit = x.productArity
                var n := 0
                while n < limit:
                    traverse(x.productElement(n))
                    n += 1
            case y :: ys:
                traverse(y)
                traverse(ys)
            case _: ()

        traverse(root)
    end pickleComments
end CommentPickler
