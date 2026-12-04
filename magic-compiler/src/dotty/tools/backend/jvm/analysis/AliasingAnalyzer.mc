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
from scala.annotation import switch
from scala.collection import AbstractIterator
from scala.collection import mutable
from .org.objectweb.asm import Opcodes
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import *
from .dotty.tools.backend.jvm.BCodeUtils import peekStack, stackTop

open class AliasingAnalyzer[V <: Value](interpreter: Interpreter[V]) extends Analyzer[V](interpreter):
    """An analyzer that uses AliasingFrames instead of bare Frames. This can be used when an analysis
       needs to track aliases, but doesn't require a more specific Frame subclass.
    """
    override open def newFrame(nLocals: Int, nStack: Int): AliasingFrame[V] =
        new AliasingFrame(nLocals, nStack)

    override open def newFrame(src: Frame[? <: V]): AliasingFrame[V] = AliasingFrame(src)
