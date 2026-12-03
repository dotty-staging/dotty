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

private[jvm] class ClassNodeMetadata(val fullName: String, val isLocal: Boolean, val position: SourcePosition, val serializedTasty: Option[Array[Byte]])
""" Metadata required for callbacks"""
