# package dotty.tools.backend.jvm.opt
from dotty.tools.backend.jvm.analysis import InitialProducer
from scala.jdk.CollectionConverters import *
from java.io import PrintWriter, StringWriter
from org.objectweb.asm.tree import AbstractInsnNode, ClassNode, InsnList, MethodNode
from org.objectweb.asm.util import ASMifier, Textifier, TraceClassVisitor, TraceMethodVisitor

object LogUtils:
    def textify(mnode: MethodNode): String =
        """Returns a human-readable representation of the code in the mnode MethodNode."""
        val trace = new TraceClassVisitor(new PrintWriter(new StringWriter))
        mnode.accept(trace)
        val sw = new StringWriter
        val pw = new PrintWriter(sw)
        trace.p.print(pw)
        sw.toString

    def textify(insn: AbstractInsnNode): String =
        """Returns a human-readable representation of the given instruction."""
        match insn:
        case (_: InitialProducer): insn.toString
        case _:
            val trace = new TraceMethodVisitor(new Textifier)
            insn.accept(trace)
            val sw = new StringWriter
            val pw = new PrintWriter(sw)
            trace.p.print(pw)
            sw.toString.trim

    def textify(insns: Iterator[AbstractInsnNode]): String =
        """Returns a human-readable representation of the given instruction sequence."""
        val trace = new TraceMethodVisitor(new Textifier)
        insns.foreach(_.accept(trace))
        val sw: StringWriter = new StringWriter
        val pw: PrintWriter = new PrintWriter(sw)
        trace.p.print(pw)
        sw.toString.trim

    def textify(insns: InsnList): String = textify(insns.iterator.asScala)
    """Returns a human-readable representation of the given instruction sequence."""
