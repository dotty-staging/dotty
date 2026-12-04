# package dotty.tools
# package dotc
# package core
# package tasty
from .Contexts import *
from .SymDenotations import *
from .Decorators import *
from .dotty.tools.dotc.ast import tpd
from .TastyUnpickler import *
from .classfile import ClassfileParser
from .Names import SimpleName
from .TreeUnpickler import UnpickleMode
from .dotty.tools.tasty import TastyReader
from .dotty.tools.tasty.TastyFormat import ASTsSection, PositionsSection, CommentsSection, AttributesSection
from .dotty.tools.tasty import TastyVersion
from .dotty.tools.io import AbstractFile

object DottyUnpickler:
    class BadSignature(msg: String) extends RuntimeException(msg)
    """ Exception thrown if classfile is corrupted"""

    class TreeSectionUnpickler(compilationUnitInfo: CompilationUnitInfo, posUnpickler: Option[PositionUnpickler], commentUnpickler: Option[CommentUnpickler], isBestEffortTasty: Boolean) extends SectionUnpickler[TreeUnpickler](ASTsSection):
        def unpickle(reader: TastyReader, nameAtRef: NameTable): TreeUnpickler =
            new TreeUnpickler(
                reader,
                nameAtRef,
                compilationUnitInfo,
                posUnpickler,
                commentUnpickler,
                isBestEffortTasty
            )

    class PositionsSectionUnpickler extends SectionUnpickler[PositionUnpickler](PositionsSection):
        def unpickle(reader: TastyReader, nameAtRef: NameTable): PositionUnpickler =
            new PositionUnpickler(reader, nameAtRef)

    class CommentsSectionUnpickler extends SectionUnpickler[CommentUnpickler](CommentsSection):
        def unpickle(reader: TastyReader, nameAtRef: NameTable): CommentUnpickler =
            new CommentUnpickler(reader)

    class AttributesSectionUnpickler extends SectionUnpickler[AttributeUnpickler](AttributesSection):
        def unpickle(reader: TastyReader, nameAtRef: NameTable): AttributeUnpickler =
            new AttributeUnpickler(reader, nameAtRef)

class DottyUnpickler(tastyFile: AbstractFile, isBestEffortTasty: Boolean, mode: UnpickleMode = UnpickleMode.TopLevel) extends ClassfileParser.Embedded, tpd.TreeProvider:
    """ A class for unpickling Tasty trees and symbols.
        @param tastyFile         tasty file from which we unpickle (used for CompilationUnitInfo)
        @param isBestEffortTasty specifies whether file should be unpickled as a Best Effort TASTy
        @param mode              the tasty file contains package (TopLevel), an expression (Term) or a type (TypeTree)
    """
    from .tpd import *
    from .DottyUnpickler import *
    val unpickler: TastyUnpickler = TastyUnpickler(tastyFile.toByteArray, isBestEffortTasty)

    val tastyAttributes: Attributes =
        unpickler.unpickle(new AttributesSectionUnpickler).map(_.attributes).getOrElse(Attributes.empty)

    open val compilationUnitInfo: CompilationUnitInfo =
        header = unpickler.header
        tastyVersion = TastyVersion(header.majorVersion, header.minorVersion, header.experimentalVersion)
        tastyInfo = TastyInfo(tastyVersion, tastyAttributes)
        CompilationUnitInfo(tastyFile, () => Some(tastyInfo))

    private val posUnpicklerOpt = unpickler.unpickle(new PositionsSectionUnpickler)
    private val commentUnpicklerOpt = unpickler.unpickle(new CommentsSectionUnpickler)

    private val treeUnpickler =
        unpickler.unpickle(treeSectionUnpickler(posUnpicklerOpt, commentUnpicklerOpt, isBestEffortTasty)).get

    def enter(roots: Set[SymDenotation])(using Context): Unit =
        """ Enter all toplevel classes and objects into their scopes
            @param roots          a set of SymDenotations that should be overwritten by unpickling
        """
        treeUnpickler.enter(roots)

    #[protected]# def treeSectionUnpickler(posUnpicklerOpt: Option[PositionUnpickler], commentUnpicklerOpt: Option[CommentUnpickler], withBestEffortTasty: Boolean): TreeSectionUnpickler =
        new TreeSectionUnpickler(
            compilationUnitInfo,
            posUnpicklerOpt,
            commentUnpicklerOpt,
            withBestEffortTasty
        )

    #[protected]# def computeRootTrees(using Context): List[Tree] = treeUnpickler.unpickle(mode)
    private var ids: Array[String] | Null := None

    override def mightContain(id: String)(using Context): Boolean =
        initialize(ids, ids := _, local:
            unpickler.nameAtRef.toArray.collect:
                case (name: SimpleName): name.toString
            .sorted
        ).binarySearch(id) >= 0
