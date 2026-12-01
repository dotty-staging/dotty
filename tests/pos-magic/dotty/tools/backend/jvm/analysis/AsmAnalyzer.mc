#[
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
]#

# package dotty.tools
# package backend.jvm
# package analysis
from .org.objectweb.asm.tree.analysis import *
from .org.objectweb.asm.tree import AbstractInsnNode, MethodNode
from .dotty.tools.backend.jvm.BCodeUtils import frameAt

trait AsmAnalyzer[V <: Value](methodNode: MethodNode, classInternalName: String, analyzer: Analyzer[V]):
    """A wrapper to make ASM's Analyzer a bit easier to use."""
    # Analysis is expensive. We sometimes don't actually need to perform it.
    # (This is much easier to than remembering to always pass analyzers by name)
    private var loaded: Boolean := False

    #[protected]# open def analysisStarting(): Unit = ()
    """ Called once, before the analysis runs."""

    open def frameAt(instruction: AbstractInsnNode): Frame[V] =
        if not loaded:
            analysisStarting()
            try: analyzer.analyze(classInternalName, methodNode)
            except AnalyzerException as ae:
                raise:
                    new AnalyzerException(None, "While processing " + classInternalName + "." + methodNode.name, ae)
            loaded := True
        analyzer.frameAt(instruction, methodNode)

open class BasicAnalyzer(methodNode: MethodNode, classInternalName: String) extends AsmAnalyzer[BasicValue](methodNode, classInternalName, new Analyzer(new BasicInterpreter))
