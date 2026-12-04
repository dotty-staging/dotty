# package dotty.tools.dotc.rewrites
from java.nio.file import Files
from scala.io import Codec
from .org.junit import Test
from .org.junit.Assert import assertEquals, fail
from .dotty.tools import DottyTest
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.util import SourceFile
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.io import AbstractFile, VirtualFile

class RewritesTest extends DottyTest:
    @Test def failedWriteBackLeavesFileIntact(): Unit =
        """ Applying the patches can fail (here, on overlapping patches); the file must not be clobbered."""
        path = Files.createTempFile("RewritesTest", ".scala")
        try:
            content = "class A { def f = 1 }\n"
            Files.writeString(path, content)
            witness val given_Context: Context = ctx.fresh.setSetting(ctx.settings.rewrite, True)

            source =
                SourceFile(AbstractFile.getFile(path), VirtualFile("_root_", Array.emptyByteArray), Codec.UTF8)

            Rewrites.patch(source, Span(6, 11), "B")
            Rewrites.patch(source, Span(8, 9), "")
            try:
                Rewrites.writeBack()
                fail("expected the overlapping patches to be rejected")
            except AssertionError: ()
            assertEquals(content, Files.readString(path))
        finally: Files.delete(path)
