# package dotty.tools.dotc
from java.io import ByteArrayOutputStream
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.Symbols import Symbol
from .dotty.tools.dotc.semanticdb.internal import MD5
from .dotty.tools.dotc.semanticdb.internal import SemanticdbOutputStream

object semanticdb:
    """Public API of the SemanticDB package.

       The `generated` package is NOT a public API, and neither is the `internal` package.
       (However, in practice `internal` is used by the presentation-compiler to avoid depending on a protobuf runtime... see `replaceProtobuf` in project/Build.scala)
    """
    type ExtractSemanticInfo = ExtractSemanticDB.ExtractSemanticInfo
    """ Compiler pass to write SemanticDB information about code."""

    type AppendDiagnostics = ExtractSemanticDB.AppendDiagnostics
    """ Compiler pass to write SemanticDB information about compiler diagnostics."""

    def textDocumentBytes(tree: tpd.Tree, path: String, sourceCode: String)(using Context): Array[Byte] =
        """ Serializes a SemanticDB text document as bytes for the given tree, path, and textual source code."""
        textDocument(tree, path, sourceCode).toByteArray

    def textDocument(tree: tpd.Tree, path: String, sourceCode: String)(using Context): TextDocument =
        """ Creates a SemanticDB text document for the given tree, path, and textual source code."""
        extractor = ExtractSemanticDB.Extractor()
        extractor.traverse(tree)
        TextDocument(
            schema = Schema.SEMANTICDB4,
            language = Language.SCALA,
            uri = path,
            text = sourceCode,
            md5 = MD5.compute(sourceCode),
            symbols = extractor.symbolInfos.toList,
            occurrences = extractor.occurrences.toList
        )

    def symbolsFromName(sym: String)(using ctx: Context): List[Symbol] =
        """ Gets SemanticDB symbols from the given name."""
        SemanticSymbolBuilder.inverseSymbol(sym)

    def symbolToName(sym: Symbol)(using Context): String =
        """ Gets the SemanticDB name of the given symbol."""
        SemanticSymbolBuilder.symbolName(sym)
