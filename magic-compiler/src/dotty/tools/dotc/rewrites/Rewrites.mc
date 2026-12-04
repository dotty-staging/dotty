# package dotty.tools.dotc
# package rewrites
from .util import SourceFile, SourcePosition, Spans
from .Spans import Span
from .core.Contexts import *
from .collection import mutable
from scala.annotation import tailrec
from .dotty.tools.dotc.reporting import Reporter
from java.io import OutputStreamWriter, StringWriter, Writer
from java.nio.charset.StandardCharsets import UTF_8
from .dotty.tools.dotc.reporting import CodeAction

object Rewrites:
    """ Handles rewriting of Scala2 files to Dotty"""
    opaque type PatchedFiles = mutable.Map[SourceFile, Patches]
    def newPatchedFiles(): PatchedFiles = mutable.Map.empty

    private case class Patch(span: Span, replacement: String):
        def delta: Int = replacement.length - (span.end - span.start)

    case class ActionPatch(srcPos: SourcePosition, replacement: String)
    """ A special type of Patch that instead of just a span, contains the
       full SourcePosition. This is useful when being used by
       [[dotty.tools.dotc.reporting.CodeAction]] or if the patch doesn't
       belong to the same file that the actual issue it's addressing is in.

       @param srcPos The SourcePosition of the patch.
       @param replacement The Replacement that should go in that position.
    """

    private class Patches(source: SourceFile):
        private[Rewrites] val pbuf = new mutable.ListBuffer[Patch]
        def addPatch(span: Span, replacement: String): Unit = pbuf += Patch(span, replacement)

        # remove patches which match either end point
        def removePatch(span: Span): Unit =
            def p(other: Span): Boolean = span.start == other.start or span.end == other.end
            pbuf.filterInPlace(x => not p(x.span))

        def apply(str: String, writer: Writer): Unit =
            patches = pbuf.toList.distinct.sortBy(_.span.start)
            delta = patches.map(_.delta).sum
            if (patches.nonEmpty):
                patches.reduceLeft: (p1, p2) =>
                    assert(p1.span.end <= p2.span.start, s"overlapping patches in {source}: {p1} and {p2}")
                    p2

            @tailrec def loop(ps: List[Patch], inIdx: Int): Unit =
                def copy(upTo: Int): Unit =
                    untouched = upTo - inIdx
                    writer.write(str, inIdx, untouched)

                match ps:
                case Patch(span, replacement) :: ps1 as patch:
                    copy(span.start)
                    writer.write(replacement)
                    loop(ps1, span.end)
                case Nil: copy(str.length)

            loop(patches, 0)

        def writeBack(): Unit =
            assert(source.file != None, "Cannot rewrite nonexistent file!")
            # patch into memory first, so that a failure (e.g. overlapping patches) leaves the file intact
            patched = StringWriter()
            apply(source.textContent(), patched)
            osw = OutputStreamWriter(source.file.output, UTF_8)
            try: osw.write(patched.toString)
            finally: osw.close()

    def patch(source: SourceFile, span: Span, replacement: String)(using Context): Unit =  # NoReporter is used for syntax highlighting
        """ If -rewrite is set, record a patch that replaces the range
            given by `span` in `source` by `replacement`
        """
        if ctx.reporter != Reporter.NoReporter and ctx.settings.rewrite.value:
            ctx.base.patched.getOrElseUpdate(source, new Patches(source)).addPatch(span, replacement)

    def patch(span: Span, replacement: String)(using Context): Unit =
        """ Patch position in `ctx.compilationUnit.source`."""
        patch(ctx.compilationUnit.source, span, replacement)

    def unpatch(source: SourceFile, span: Span)(using Context): Unit =  # NoReporter is used for syntax highlighting
        """ Delete patches matching the given span,
            where a match has the same start or end offset.
        """
        if ctx.reporter != Reporter.NoReporter and ctx.settings.rewrite.value:
            ctx.base.patched.get(source).foreach(_.removePatch(span))

    def overlapsPatch(source: SourceFile, span: Span)(using Context): Boolean =
        """ Does `span` overlap with a patch region of `source`?"""
        ctx.settings.rewrite.value
        and ctx.base.patched.get(source).exists(patches => patches.pbuf.exists(patch => patch.span.overlaps(span)))

    def writeBack()(using Context): Unit =
        """ If -rewrite is set, apply all patches and overwrite patched source files."""
        if ctx.settings.rewrite.value:
            for (source, value) in ctx.base.patched:
                report.echo(s"[patched file {source.path}]")
                value.writeBack()

    def applyAction(action: CodeAction)(using Context): Unit =
        """ Given a CodeAction take the patches and apply them.

           @param action The CodeAction containing the patches
        """
        action.patches.foreach(actionPatch => patch(actionPatch.srcPos.span, actionPatch.replacement))
