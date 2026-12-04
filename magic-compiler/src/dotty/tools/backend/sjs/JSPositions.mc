# package dotty.tools.backend.sjs
from java.net import URI, URISyntaxException
from .dotty.tools.dotc.core import *
from .Contexts import *
from .Decorators import em
from .dotty.tools.dotc import report
from .dotty.tools.dotc.util import SourceFile, SourcePosition
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.sjs import ir

open class JSPositions()(using Context):
    """ Conversion utilities from dotty Positions to IR Positions."""
    from .JSPositions import *

    private val sourceURIMaps: List[URIMap] =
        ctx.settings.scalajsMapSourceURI.value.flatMap: option =>
            uris = option.split("->")
            if (uris.length != 1 and uris.length != 2):
                report.error("-scalajs-mapSourceURI needs one or two URIs as argument (separated by '->').")
                Nil
            else:
                try:
                    val `from` = new URI(uris.head)
                    to = uris.lift(1).map(str => new URI(str))
                    URIMap(`from`, to) :: Nil
                except URISyntaxException as e:
                    report.error(em"{e.getInput} is not a valid URI")
                    Nil

    private def sourceAndSpan2irPos(source: SourceFile, span: Span): ir.Position =
        if (not span.exists): ir.Position.NoPosition
        else:
            # dotty positions and IR positions are both 0-based
            irSource = span2irPosCache.toIRSource(source)
            point = span.point
            line = source.offsetToLine(point)
            column = source.column(point)
            ir.Position(irSource, line, column)

    witness object span2irPos extends ImplicitConversion:
        """ Implicit conversion from dotty Span to ir.Position."""
        def apply(span: Span): ir.Position = sourceAndSpan2irPos(ctx.compilationUnit.source, span)

    witness def implicitSpan2irPos(using span: Span): ir.Position =
        """ Implicitly materializes an ir.Position from an implicit dotty Span."""
        span2irPos(span)

    witness def implicitSourcePos2irPos(using sourcePos: SourcePosition): ir.Position =
        """ Implicitly materializes an ir.Position from an implicit dotty SourcePosition."""
        sourceAndSpan2irPos(sourcePos.source, sourcePos.span)

    private object span2irPosCache:
        private var lastDotcSource: SourceFile | Null := None
        private var lastIRSource: ir.Position.SourceFile | Null := None

        def toIRSource(dotcSource: SourceFile): ir.Position.SourceFile =
            if (dotcSource != lastDotcSource):
                lastIRSource := convert(dotcSource)
                lastDotcSource := dotcSource
            lastIRSource.nn

        private def convert(dotcSource: SourceFile): ir.Position.SourceFile =
            dotcSource.jfile.map: file =>
                srcURI = file.toURI
                sourceURIMaps.collectFirst:
                    case URIMap(_ as `from`, to) if `from`.relativize(srcURI) != srcURI:
                        relURI = `from`.relativize(srcURI)
                        to.fold(relURI)(_.resolve(relURI))
                .getOrElse(srcURI)
            .orElseGet: () =>
                match dotcSource.path:
                case "":
                    # creating a virtualfile: URI with an empty scheme-specific part is not allowed
                    ir.Position.NoPosition.source
                case path: new java.net.URI("virtualfile", #[ Pseudo-Scheme ]# path, #[ Scheme-specific part ]# None)  # Fragment

object JSPositions:
    case class URIMap(`from`: URI, to: Option[URI])
