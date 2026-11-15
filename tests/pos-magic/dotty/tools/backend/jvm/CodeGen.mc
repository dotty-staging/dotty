# package dotty.tools.backend.jvm
from dotty.tools.backend.jvm.BTypes import InternalName
from dotty.tools.backend.jvm.opt import GlobalOptimizer, LocalOptimizer
from dotty.tools.dotc.ast.Trees import PackageDef
from dotty.tools.dotc.ast.tpd import EmptyTree, Tree, TypeDef, ValDef
from dotty.tools.dotc.core.Contexts import Context, atPhase
from dotty.tools.dotc.core.Decorators import em
from dotty.tools.dotc.core.Phases import Phase, sbtExtractDependenciesPhase
from dotty.tools.dotc.core.StdNames import nme
from dotty.tools.dotc.core.Symbols import ClassSymbol
from dotty.tools.dotc.core import TypeError
from dotty.tools.dotc.core.tasty import TastyUnpickler
from dotty.tools.dotc.interfaces import CompilerCallback
from dotty.tools.dotc.profile import ProfiledThreadPool
from dotty.tools.dotc import CompilationUnit, report
from dotty.tools.dotc.sbt import ExtractDependencies
from dotty.tools.dotc.sbt.interfaces import IncrementalCallback
from dotty.tools.dotc.util import SourcePosition
from dotty.tools.io import FileWriters
from org.objectweb.asm import ClassTooLargeException, ClassWriter, MethodTooLargeException
from org.objectweb.asm.tree import ClassNode
from java.io import IOException
from java.nio.channels import ClosedByInterruptException
from java.util.concurrent import ExecutionException, Executor, ExecutorService, Future, FutureTask
from scala.annotation import constructorOnly
from scala.collection import mutable
from scala.collection.mutable import ListBuffer

class CodeGen(ownerPhase: Phase, gen: BCode, localOpt: Option[LocalOptimizer], globalOpt: Option[GlobalOptimizer])(using @constructorOnly initctx: Context):
    # Save the compiler callbacks to avoid having to capture a Context
    private val compilerCallback = initctx.compilerCallback
    private val incrementalCallback = initctx.incCallback
    # Keep track of written class names so we can report (potential) conflicts
    private val caseInsensitiveClassNames = new java.util.HashMap[String, (String, SourcePosition)]

    # Create the classfile writer now to avoid having to capture a Context
    private val classfileWriter =
        FileWriters.ClassfileWriter(
            initctx.settings.outputDir.value,
            initctx.settings.XmainClass.valueSetByUser,
            initctx.settings.XjarCompressionLevel.value,
            initctx.settings.Xdumpclasses.value
        )

    # Let the profiler create an executor in the multithreaded case, since individual threads need to be profiled
    private val executor: Executor =
        match initctx.settings.YbackendParallelism.value:
        case 1: _.run()
        case n:
            # The thread pool queue is limited in size. When it's full,
            # a new task is executed on the main thread, which provides back-pressure.
            # The queue size is large enough to ensure that running a task on the main thread does
            # not take longer than to exhaust the queue for the backend workers.
            val queueSize = initctx.settings.YbackendWorkerQueue.valueSetByUser.getOrElse(n * 2)
            ProfiledThreadPool.newExecutor(ownerPhase, initctx.profiler, n, queueSize, "gen-class-handler")

    # Java's Executor doesn't let us tell whether there is ongoing work, so we must keep track of that ourselves.
    # We anyway need to keep track of the path in order to show it in error messages if something went deeply wrong.
    private val submittedExecutions = ListBuffer.empty[(FutureTask[Unit], String)]
    # If we are globally optimizing, we can only emit class nodes to files once we have them all
    private val pendingClassNodes = ListBuffer.empty[(ClassNode, ClassNodeMetadata)]

    def addCompilationUnit()(using ctx: Context): Unit =
        """ Adds the context's compilation unit to the work queue of units to be generated."""
        def iterateTypeDefs(tree: Tree): List[TypeDef] =
            match tree:
            case (td: TypeDef): List(td)
            case PackageDef(_, stats): stats.flatMap(iterateTypeDefs)
            case EmptyTree | (_: ValDef): Nil

        # Begin by generating class nodes.
        # This must be done on the main thread because it requires a Context.
        # Once we have the class node(s), we can emit any necessary error or warning related to names,
        # but order is not deterministic so we enforce lexicographic order for error-reporting
        val generatedClassNodes =
            iterateTypeDefs(ctx.compilationUnit.tpdTree).flatMap(generateClassNodes).sortBy((cn, _) => cn.name).tapEach: (cn, meta) =>
                warnCaseInsensitiveOverwrite(cn.name, meta.position)

        # If we are doing global optimizations, we must collect class nodes and wait until we have them all,
        # i.e., until `finish` is called.
        # Otherwise, we can already schedule their generation in background threads.
        match globalOpt:
        case Some(_): pendingClassNodes ++= generatedClassNodes
        case `None`: schedule(generatedClassNodes)

    def finish(allUnits: List[CompilationUnit])(using ctx: Context): Unit =
        """ Ensures all work is finished, files have been generated. Only call once per instance."""
        # If we are running global optimizations, we haven't scheduled anything yet; run such optimizations first, then schedule everything.
        # Otherwise, we have scheduled everything already.
        match globalOpt:
        case Some(opt):
            opt.run(
                pendingClassNodes.map((n, m) => (n, m.position.source.path)),
                i => report.optimizerWarning(i.msg, i.site, i.pos)
            )
            schedule(pendingClassNodes)
            # Ensure we don't keep any potentially large objects alive for any more time than necessary.
            pendingClassNodes.clear()
        case `None`: assert(pendingClassNodes.isEmpty)
        # At this point all we need to do is wait.
        for (submitted, path) in submittedExecutions:
            try: submitted.get()
            except ExecutionException as ex:
                # Handle interruption-related exceptions, as well as exceptions that aren't compiler bugs,
                # and rethrow the rest so the general compiler exception handler can deal with them.
                match ex.getCause:
                case (_: ClosedByInterruptException): raise new InterruptedException
                case (e: (ClassTooLargeException | MethodTooLargeException | IOException)):
                    report.error(s"Error while emitting {path}\n{e.getMessage}")
                case e: raise e
        # Finally, call the source compilation callback if requested.
        # This is later than possible but correct.
        if compilerCallback != None: allUnits.foreach(u => compilerCallback.onSourceCompiled(u.source))

    #[ Frees resources used by the code generation. Only call once per instance. ]#
    def close(): Unit =
        classfileWriter.close()
        match executor:
        case (pool: ExecutorService): pool.shutdownNow()
        case _: ()

    # This method MUST NOT take a Context, since it schedules work for concurrent execution
    private def schedule(classNodes: Iterable[(ClassNode, ClassNodeMetadata)]): Unit =
        for (classNode, metadata) in classNodes:
            # We want to release memory for GC as soon as processing is done, even if the Future is still referenced
            val classNodeRef = scala.runtime.ObjectRef(classNode)
            val metadataRef = scala.runtime.ObjectRef(metadata)

            val future =
                FutureTask: () =>
                    val serializedClassNode = serializeClassNode(classNodeRef.elem)
                    writeSerializedClassNode(classNodeRef.elem, metadataRef.elem, serializedClassNode)
                    classNodeRef.elem := None
                    metadataRef.elem := None

            executor.execute(future)
            submittedExecutions += (future, metadata.position.source.path)

    private def generateClassNodes(typeDef: TypeDef)(using ctx: Context): List[(ClassNode, ClassNodeMetadata)] =
        val typeSym = typeDef.symbol
        try:
            # First, generate the class nodes; the mirror is only generated if needed.
            val mainClassNode = gen.genClassNode(typeDef)
            val mirrorClassNode = gen.genMirrorClassNode(typeDef)

            # If the type def represents a class, and we have TASTY available, we must emit a TASTY attribute.
            # We must also store the TASTY for later emitting.
            val serializedTasty =
                match typeSym:
                case (classSymbol: ClassSymbol):
                    match ctx.compilationUnit.pickled.get(classSymbol):
                    case Some(func):
                        val forced = func()
                        val nodeWithTastyAttribute = mirrorClassNode.getOrElse(mainClassNode)
                        addTastyUuidToClassNode(nodeWithTastyAttribute, forced)
                        Some(forced)
                    case `None`: `None`
                case _: `None`

            # Precompute callback-related information,
            val (fullName, isLocal) =
                atPhase(sbtExtractDependenciesPhase):
                    (ExtractDependencies.classNameAsString(typeDef.symbol), typeDef.symbol.isLocal)
            # and return the nodes decorated with this info.
            match mirrorClassNode:
            case Some(mirror):
                List(
                    (mainClassNode, ClassNodeMetadata(fullName, isLocal, typeSym.sourcePos, `None`)),
                    (mirror, ClassNodeMetadata(fullName, isLocal, typeSym.sourcePos, serializedTasty))
                )
            case `None`:
                List((mainClassNode, ClassNodeMetadata(fullName, isLocal, typeSym.sourcePos, serializedTasty)))
        except TypeError as ex:
            report.error(s"Error while emitting {ctx.compilationUnit.source}\n{ex.getMessage}", typeSym.srcPos)
            Nil

    private def warnCaseInsensitiveOverwrite(name: String, pos: SourcePosition)(using Context): Unit =
        match caseInsensitiveClassNames.putIfAbsent(name.toLowerCase, (name, pos)):
        case None: ()
        case (dupName, dupPos):
            val locationAddendum =
                if pos.source.path == dupPos.source.path: "" else: s" (defined in {dupPos.source.name})"

            if name == dupName:
                report.error(
                    em"{dotted(name)} and {dotted(dupName)} produce classes that overwrite one another",
                    pos
                )
            else:
                report.warning(
                    em"Generated class {dotted(name)} differs only in case from {dotted(dupName)}{locationAddendum}.\n                |  Such classes will overwrite one another on case-insensitive filesystems.",
                    pos
                )

    private def addTastyUuidToClassNode(classNode: ClassNode, serializedTasty: Array[Byte]): Unit =
        # TASTY attribute is created but only the UUID bytes are stored in it.
        # A TASTY attribute has length 16 if and only if the .tasty file exists.
        val uuidBytes = TastyUnpickler.getUuidBytes(serializedTasty)

        val dataAttr =
            BCodeUtils.createJAttribute(nme.TASTYATTR.mangledString, uuidBytes, 0, uuidBytes.length)

        classNode.visitAttribute(dataAttr)

    private def serializeClassNode(classNode: ClassNode): Array[Byte] =
        def collectNestedClasses(): (Iterable[ClassBType], Iterable[ClassBType]) =
            """ Visit the class node and collect all referenced nested classes."""
            val c =
                new NestedClassesCollector[ClassBType](nestedOnly = True):
                    override def declaredNestedClasses(internalName: InternalName): List[ClassBType] =
                        gen.classBTypeCache().previouslyConstructedClassBType(internalName).get.info.nestedClasses

                    override def getClassIfNested(internalName: InternalName): Option[ClassBType] =
                        val c = gen.classBTypeCache().previouslyConstructedClassBType(internalName).get
                        Option.when(c.isNestedClass)(c)

            c.visit(classNode)
            (c.declaredInnerClasses, c.referredInnerClasses)

        def addInnerClasses(declaredInnerClasses: Iterable[ClassBType], refedInnerClasses: Iterable[ClassBType]): Unit =
            """Populates the InnerClasses JVM attribute with `refedInnerClasses`. See also the doc on inner
               classes in BTypes.scala.

               `refedInnerClasses` may contain duplicates, need not contain the enclosing inner classes of
               each inner class it lists (those are looked up and included).

               This method serializes in the InnerClasses JVM attribute in an appropriate order,
               not necessarily that given by `refedInnerClasses`.
            """
            # sorting ensures nested classes are listed after their enclosing class thus satisfying the Eclipse Java compiler
            val allNestedClasses = new mutable.TreeSet[ClassBType](using Ordering.by(_.internalName))
            allNestedClasses ++= declaredInnerClasses
            refedInnerClasses.foreach(allNestedClasses ++= _.enclosingNestedClassesChain)
            for nestedClass in allNestedClasses:
                # Extract the innerClassEntry - we know it exists, enclosingNestedClassesChain only returns nested classes.
                val Some(e) = (nestedClass.innerClassAttributeEntry: @unchecked)
                classNode.visitInnerClass(e.name, e.outerName, e.innerName, e.flags)

        # Do local optimizations on the class node if requested
        localOpt.foreach(opt => opt.run(classNode))
        # Ensure we indicate all used inner classes, as required by the JVM
        classNode.innerClasses.clear()
        val (declared, referred) = collectNestedClasses()
        addInnerClasses(declared, referred)
        # Finally, convert the class node to bytes
        val writer = new ClassWriterWithBTypeLub(gen.classBTypeCache())
        # Lift all ASM-imposed limits, trust the frontend, otherwise some valid code cannot ebe compiled
        # (e.g., in `tests/pos/t10387b.scala` and `tests/pos/big-code.scala`)
        writer.setComputeLimits(Int.MaxValue, Long.MaxValue)
        classNode.accept(writer)
        writer.toByteArray

    private def writeSerializedClassNode(classNode: ClassNode, metadata: ClassNodeMetadata, serialized: Array[Byte]): Unit =
        TraceUtils.traceSerializedClassIfRequested(classNode.name, serialized)
        val dottedName = dotted(classNode.name)
        val writtenClassFile = classfileWriter.writeClass(dottedName, serialized)
        metadata.serializedTasty.foreach(classfileWriter.writeTasty(classNode.name, _))
        match compilerCallback:
        case None: ()
        case cb: cb.onClassGenerated(metadata.position.source, writtenClassFile, dottedName)
        match incrementalCallback:
        case None: ()
        case cb if metadata.isLocal:
            cb.generatedLocalClass(metadata.position.source, writtenClassFile.jpath)
        case cb if not cb.enabled():
            # callback is not enabled, so nonLocalClasses were not reported in ExtractAPI
            cb.generatedNonLocalClass(
                metadata.position.source,
                writtenClassFile.jpath,
                dottedName,
                metadata.fullName
            )
        case cb: ()

    private def dotted(name: String): String = name.replace("/", ".")

private class ClassNodeMetadata(val fullName: String, val isLocal: Boolean, val position: SourcePosition, val serializedTasty: Option[Array[Byte]])
""" Metadata required for callbacks"""

private class ClassWriterWithBTypeLub(cache: ClassBType.Cache) extends ClassWriter(ClassWriter.COMPUTE_MAXS | ClassWriter.COMPUTE_FRAMES):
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
        val a = cache.previouslyConstructedClassBType(inameA).get
        val b = cache.previouslyConstructedClassBType(inameB).get
        val lub = a.jvmWiseLUB(b, objectBType)
        val lubName = lub.internalName
        assert(lubName != "scala/Any")
        lubName  # ASM caches the answer during the lifetime of a ClassWriter. We outlive that. Not sure whether caching on our side would improve things.
