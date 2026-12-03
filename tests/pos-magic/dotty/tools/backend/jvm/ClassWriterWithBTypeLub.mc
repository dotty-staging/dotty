# package dotty.tools.backend.jvm
from .BTypes import ClassBType
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.opt import GlobalOptimizer, LocalOptimizer
from .dotty.tools.dotc.ast.Trees import PackageDef
from .dotty.tools.dotc.ast.tpd import EmptyTree, Tree, TypeDef, ValDef
from .dotty.tools.dotc.core.Contexts import Context, atPhase
from .dotty.tools.dotc.core.Decorators import em
from .dotty.tools.dotc.core.Phases import Phase, sbtExtractDependenciesPhase
from .dotty.tools.dotc.core.StdNames import nme
from .dotty.tools.dotc.core.Symbols import ClassSymbol
from .dotty.tools.dotc.core.TypeErrors import TypeError
from .dotty.tools.dotc.core.tasty import TastyUnpickler
from .dotty.tools.dotc.interfaces import CompilerCallback
from .dotty.tools.dotc.profile import ProfiledThreadPool
from .dotty.tools.dotc import CompilationUnit, report
from .dotty.tools.dotc.sbt import ExtractDependencies
from .dotty.tools.dotc.sbt.interfaces import IncrementalCallback
from .dotty.tools.dotc.util import SourcePosition
from .dotty.tools.io import FileWriters
from .org.objectweb.asm import ClassTooLargeException, ClassWriter, MethodTooLargeException
from .org.objectweb.asm.tree import ClassNode
from java.io import IOException
from java.nio.channels import ClosedByInterruptException
from java.util.concurrent import ExecutionException, Executor, ExecutorService, Future, FutureTask
from scala.annotation import constructorOnly
from scala.collection import mutable
from scala.collection.mutable import ListBuffer

private[jvm] class ClassWriterWithBTypeLub(cache: ClassBType.Cache) extends ClassWriter(ClassWriter.COMPUTE_MAXS | ClassWriter.COMPUTE_FRAMES):
    """An `asm.ClassWriter` that uses `jvmWiseLUB()`
       The internal name of the least common ancestor of the types given by inameA and inameB.
       It's what ASM needs to know in order to compute stack map frames, http://asm.ow2.org/doc/developer-guide.html#controlflow
       Background:
       http://gallium.inria.fr/~xleroy/publi/bytecode-verification-JAR.pdf
       the jvm-languages thread gmane.comp.java.vm.languages/2293 (no longer online)
       https://github.com/scala/bug/issues/3872
    """
    private val objectBType =
        cache.previouslyConstructedClassBType(ClassBType.javaLangObjectInternalName).get

    override def getCommonSuperClass(inameA: String, inameB: String): String =
        # All types that appear in a class node need to have their ClassBType cached,
        # i.e., have been loaded either from symbols or from class files.
        a = cache.previouslyConstructedClassBType(inameA).get
        b = cache.previouslyConstructedClassBType(inameB).get
        lub = a.jvmWiseLUB(b, objectBType)
        lubName = lub.internalName
        assert(lubName != "scala/Any")
        lubName  # ASM caches the answer during the lifetime of a ClassWriter. We outlive that. Not sure whether caching on our side would improve things.
