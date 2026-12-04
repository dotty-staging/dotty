# package dotty.tools.dotc
# package sbt
from java.nio.file import Path
from java.util import EnumSet
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.NameOps import *
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.core.StdNames import nme, str
from .dotty.tools.dotc.core.Phases import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Denotations import StaleSymbol
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.typer.Applications import *
from .dotty.tools.dotc.util import NoSourcePosition, SrcPos
from .dotty.tools import io, printOnAssertionError
from .dotty.tools.io import AbstractFile
from .xsbti import UseScope
from .xsbti.api import DependencyContext
from .xsbti.api.DependencyContext import *
from scala.jdk.CollectionConverters import *
from scala.collection import mutable
from scala.io import Codec

private[sbt] open class ExtractDependenciesCollector(rec: DependencyRecorder) extends AbstractExtractDependenciesCollector(rec):
    """ Extract the dependency information of a compilation unit.

        This extracts the symbol dependencies in the written code.
        There are further extractions performed in the Inlining phase later.

        To understand why we track the used names see the section "Name hashing
        algorithm" in http://www.scala-sbt.org/0.13/docs/Understanding-Recompilation.html
        To understand why we need to track dependencies introduced by inheritance
        specially, see the subsection "Dependencies introduced by member reference and
        inheritance" in the "Name hashing algorithm" section.
    """
    from .tpd import *

    override open def traverse(tree: Tree)(using Context): Unit =
        """ Traverse the tree of a source file and record the dependencies and used names which
            can be retrieved using DependencyRecorder.
        """
        printOnAssertionError(i"assertion failed while traversing {tree}"):
            recordTree(tree)
            recordInlineCallArgs(tree)
            match tree:
            case (tree: Inlined) if not tree.inlinedFromOuterScope:
                # The inlined call is normally ignored by TreeTraverser but we need to
                # record it as a dependency
                traverse(tree.call)
            # traverseChildren(tree)
            case (vd: ValDef) if vd.symbol.`is`(ModuleVal): ()
            # Don't visit module val
            case (t: Template) if t.symbol.owner.`is`(ModuleClass):
                # Don't visit self type of module class
                traverse(t.constr)
                t.parents.foreach(traverse)
                t.body.foreach(traverse)
            case _: traverseChildren(tree)
end ExtractDependenciesCollector
