# package dotty.tools
# package dotc
# package interactive
from ast import tpd
from core import *
from Contexts import *
from NameOps import *
from Symbols import *
from StdNames import *
from util import *
from util.Spans import *

case class SourceTree(tree: tpd.Import | tpd.NameTree, source: SourceFile):
    """A `tree` coming from `source`

       `tree` can be either an `Import` or a `NameTree`.
    """
    def pos(using Context): SourcePosition = source.atSpan(tree.span)
    """ The position of `tree`"""

    def namePos(using Context): SourcePosition =
        """ The position of the name in `tree`"""
        match tree:
        case (tree: tpd.NameTree):
            # FIXME: Merge with NameTree#namePos ?
            val treeSpan = tree.span
            if (treeSpan.isZeroExtent or tree.name.toTermName == nme.ERROR): NoSourcePosition
            else:
                # Constructors are named `<init>` in the trees, but `this` in the source.
                val nameLength =
                    match tree.name:
                    case nme.CONSTRUCTOR: nme.this_.length
                    case other: other.stripModuleClassSuffix.show.length

                val position =
                    # FIXME: This is incorrect in some cases, like with backquoted identifiers,
                    #        see https://github.com/scala/scala3/pull/1634#issuecomment-257079436
                    val (start, end) =
                        if (not treeSpan.isSynthetic): (treeSpan.point, treeSpan.point + nameLength)
                        else:
                            # If we don't have a point, we need to find it
                            (treeSpan.end - nameLength, treeSpan.end)
                    Span(start, end, start)

                # Don't widen the span, only narrow.
                # E.g. The star in a wildcard export is 1 character,
                # and that is the span of the type alias that results from it
                # but the name may very well be larger, which we don't want.
                val span1 = if treeSpan.contains(position): position else: treeSpan
                source.atSpan(span1)
        case _: NoSourcePosition

object SourceTree:
    def fromSymbol(sym: ClassSymbol, id: String = "")(using Context): List[SourceTree] =
        if (sym == defn.SourceFileAnnot or #[ FIXME: No SourceFile annotation on SourceFile itself ]# not sym.source.exists): #[ FIXME: We cannot deal with external projects yet ]# Nil
        else:
            from ast.Trees import *

            def sourceTreeOfClass(tree: tpd.Tree): Option[SourceTree] =
                match tree:
                case PackageDef(_, stats): stats.flatMap(sourceTreeOfClass).headOption
                case (tree: tpd.TypeDef) if tree.symbol == sym: Some(SourceTree(tree, sym.source))
                case _: `None`

            def sourceImports(tree: tpd.Tree, sourceFile: SourceFile): List[SourceTree] =
                match tree:
                case PackageDef(_, stats): stats.flatMap(sourceImports(_, sourceFile))
                case (imp: tpd.Import): SourceTree(imp, sourceFile) :: Nil
                case _: Nil

            val tree = sym.rootTreeContaining(id)
            match sourceTreeOfClass(tree):
            case Some(namedTree): namedTree :: sourceImports(tree, namedTree.source)
            case `None`: Nil
