# package dotty.tools
# package dotc
# package transform
# package init
from ast.tpd import *
from core import *
from util import Property
from util import SourcePosition
from Types import *
from Symbols import *
from Contexts import *
from Trace import Trace

object Errors:
    private val IsFromPromotion = new Property.Key[Boolean]

    sealed trait Error:
        def trace: Trace
        def show(using Context): String
        def pos(using Context): SourcePosition = Trace.position(using trace).sourcePos

        def stacktrace(using Context): String =
            val preamble: String =
                if ctx.property(IsFromPromotion).nonEmpty: " Promotion trace:\n" else: " Calling trace:\n"

            Trace.buildStacktrace(trace, preamble)

        def issue(using Context): Unit = report.warning(show, self.pos)
    end Error

    override def toString() = self.getClass.getName

    case class AccessNonInit(field: Symbol)(val trace: Trace) extends Error:
        """ Access non-initialized field"""
        def source: Tree = Trace.position(using trace)
        def show(using Context): String = "Access non-initialized " + field.show + "." + stacktrace
        override def pos(using Context): SourcePosition = field.sourcePos

    case class PromoteError(msg: String)(val trace: Trace) extends Error:
        def show(using Context): String = msg + stacktrace
    """ Promote a value under initialization to fully-initialized"""

    case class AccessCold(field: Symbol)(val trace: Trace) extends Error:
        def show(using Context): String =
            "Access field " + field.show + " on an uninitialized (Cold) object." + stacktrace

    case class CallCold(meth: Symbol)(val trace: Trace) extends Error:
        def show(using Context): String =
            "Call method " + meth.show + " on an uninitialized (Cold) object." + stacktrace

    case class CallUnknown(meth: Symbol)(val trace: Trace) extends Error:
        def show(using Context): String =
            val prefix =
                if meth.`is`(Flags.Method): "Calling the external method " else: "Accessing the external field"

            prefix + meth.show + " may cause initialization errors." + stacktrace

    case class UnsafePromotion(msg: String, error: Error)(val trace: Trace) extends Error:
        """ Promote a value under initialization to fully-initialized"""
        def show(using Context): String =
            msg + stacktrace + "\n" + "Promoting the value to transitively initialized (Hot) failed due to the following problem:\n" + local:
                val ctx2 = ctx.withProperty(IsFromPromotion, Some(True))
                error.show(using ctx2)

    case class UnsafeLeaking(error: Error, nonHotOuterClass: Symbol, argsIndices: List[Int])(val trace: Trace) extends Error:
        """ Unsafe leaking a non-hot value as constructor arguments

            Invariant: argsIndices.nonEmpty
        """
        def show(using Context): String =
            "Problematic object instantiation: " + argumentInfo() + stacktrace + "\n" + "It leads to the following error during object initialization:\n" + error.show

        private def punctuation(i: Int): String =
            if i == argsIndices.size - 2: " and "
            else if i == argsIndices.size - 1: ""
            else: ", "

        private def argumentInfo()(using Context): String =
            val multiple = argsIndices.size > 1 or nonHotOuterClass.exists

            val init =
                if nonHotOuterClass.exists: "the outer " + nonHotOuterClass.name.show + ".this" + punctuation(-1)
                else: ""

            val subject =
                argsIndices.zipWithIndex.foldLeft(init):
                    case (acc, (pos, i)):
                        val text1 = "arg " + pos.toString
                        val text2 = text1 + punctuation(i)
                        acc + text2

            val verb = if multiple: " are " else: " is "
            val adjective = "not transitively initialized (Hot)."
            subject + verb + adjective
