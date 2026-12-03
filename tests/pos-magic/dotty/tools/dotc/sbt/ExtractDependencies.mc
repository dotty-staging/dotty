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

open class ExtractDependencies extends Phase:
    """ This phase collects information on classes' dependencies for sbt.
        For Scala sources, they are sent in `Inlining`, after the dependencies of inlined code are added.

        This is used by sbt for incremental recompilation. Briefly, when a file
        changes sbt will recompile it, if its API has changed (determined by what
        `ExtractAPI` sent) then sbt will determine which reverse-dependencies
        (determined by what `ExtractDependencies` sent) of the API have to be
        recompiled depending on what changed.

        See the documentation of `ExtractDependenciesCollector`, `ExtractAPI`,
        `ExtractAPICollector` and
        http://www.scala-sbt.org/0.13/docs/Understanding-Recompilation.html for more
        information on how sbt incremental compilation works.

        The following flags affect this phase:
         -Yforce-sbt-phases

        @see ExtractAPI
    """
    from .ExtractDependencies import *
    override open def phaseName: String = ExtractDependencies.name
    override open def description: String = ExtractDependencies.description
    override open def isRunnable(using Context): Boolean = super.isRunnable and ctx.runZincPhases
    # Check no needed. Does not transform trees
    override open def isCheckable: Boolean = False
    # when `-Xjava-tasty` is set we actually want to run this phase on Java sources
    override open def skipIfJava(using Context): Boolean = False

    # This phase should be run directly after `Frontend`, if it is run after
    # `PostTyper`, some dependencies will be lost because trees get simplified.
    # See the scripted test `constants` for an example where this matters.
    # TODO: Add a `Phase#runsBefore` method ?

    #[protected]# open def run(using Context): Unit =
        unit = ctx.compilationUnit
        rec = unit.depRecorder
        collector = ExtractDependenciesCollector(rec)
        collector.traverse(unit.tpdTree)
        # Java units are normally dropped after typer, so don't reach here.
        # With `-Xjava-tasty`, they do reach here, but they don't reach `Inlining`, where dependencies
        # are reported to zinc. So do that here for Java units.
        if unit.typedAsJava: rec.sendToZinc()

object ExtractDependencies:
    val name: String = "sbt-deps"
    val description: String = "collects information on classes' dependencies for sbt"

    def classNameAsString(sym: Symbol)(using Context): String =
        """ Construct String name for the given sym.
           See https://github.com/sbt/zinc/blob/v1.9.6/internal/zinc-apiinfo/src/main/scala/sbt/internal/inc/ClassToAPI.scala#L86-L99

           For a Java nested class M of a class C returns C's canonical name + "." + M's simple name.
        """
        def isJava(sym: Symbol)(using Context): Boolean =
            match Option(sym.source):
            case Some(src): src.toString.endsWith(".java")
            case `None`: False

        def classNameAsString0(sym: Symbol)(using Context): String =
            sym.fullName.stripModuleClassSuffix.toString

        def javaClassNameAsString(sym: Symbol)(using Context): String =
            if sym.owner.isClass and not sym.owner.isEffectiveRoot:
                javaClassNameAsString(sym.owner) + "." + sym.name.stripModuleClassSuffix.toString
            else: classNameAsString0(sym)

        if isJava(sym): javaClassNameAsString(sym) else: classNameAsString0(sym)

    def internalError(msg: => String, pos: SrcPos = NoSourcePosition)(using Context): Unit =
        """ Report an internal error in incremental compilation."""
        report.error(
            em"Internal error in the incremental compiler while compiling {ctx.compilationUnit.source}: {msg}",
            pos
        )
