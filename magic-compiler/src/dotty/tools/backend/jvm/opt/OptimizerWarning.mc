# package dotty.tools.backend.jvm.opt
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.dotc.reporting import Message
from .dotty.tools.dotc.util import SourcePosition, SrcPos
from .org.objectweb.asm.tree import AbstractInsnNode

sealed trait OptimizerWarning:
    def emitWarning(settings: OptimizerSettings): Boolean

object OptimizerWarning:
    sealed trait MissingBytecodeWarning extends OptimizerWarning:
        override def toString: String =
            match self:
            case ClassNotFound(internalName):
                s"The classfile for {internalName} could not be found on the compilation classpath."
            case MethodNotFound(name, descriptor, ownerInternalName, missingClass):
                missingClassWarning =
                    match missingClass:
                    case `None`: ""
                    case Some(c): s"\nNote that class {c.internalName} could not be found on the Scala classpath."

                s"The method {name}{descriptor} could not be found in the class {ownerInternalName} or any of its parents." + missingClassWarning
            case FieldNotFound(name, descriptor, ownerInternalName, missingClass):
                s"The field node {name}{descriptor} could not be found because the classfile {ownerInternalName} cannot be found on the classpath." + missingClass.map(c => s" Reason:\n{c}").getOrElse("")

        def emitWarning(settings: OptimizerSettings): Boolean =
            match self:
            case ClassNotFound(_): settings.optWarningNoInlineMissingBytecode
            case MethodNotFound(_, _, _, missing) as m:
                if (m.isArrayMethod): False
                else: settings.optWarningNoInlineMissingBytecode or missing.exists(_.emitWarning(settings))
            case FieldNotFound(_, _, _, missing):
                settings.optWarningNoInlineMissingBytecode or missing.exists(_.emitWarning(settings))

    case class ClassNotFound(internalName: InternalName) extends MissingBytecodeWarning

    case class MethodNotFound(name: String, descriptor: String, ownerInternalNameOrArrayDescriptor: InternalName, missingClass: Option[ClassNotFound]) extends MissingBytecodeWarning:
        def isArrayMethod: Boolean = ownerInternalNameOrArrayDescriptor.charAt(0) == c'['

    case class FieldNotFound(name: String, descriptor: String, ownerInternalName: InternalName, missingClass: Option[ClassNotFound]) extends MissingBytecodeWarning

    case class NoClassBTypeInfo(cause: MissingBytecodeWarning) extends OptimizerWarning:
        override def toString: String = cause.toString
        def emitWarning(settings: OptimizerSettings): Boolean = cause.emitWarning(settings)

    sealed trait CalleeInfoWarning extends OptimizerWarning:
        """Used in the CallGraph for nodes where an issue occurred determining the callee information."""
        def declarationClass: InternalName
        def name: String
        def descriptor: String

        private def warningMessageSignature =
            OptimizerUtils.methodSignature(declarationClass, name, descriptor)

        override def toString: String =
            match self:
            case MethodInlineInfoIncomplete(_, _, _, cause):
                s"The inline information for {warningMessageSignature} may be incomplete:\n" + cause
            case MethodInlineInfoMissing(_, _, _, cause):
                s"No inline information for method {warningMessageSignature} could be found." + cause.map(" Possible reason:\n" + _).getOrElse("")
            case MethodInlineInfoError(_, _, _, cause):
                s"Error while computing the inline information for method {warningMessageSignature}:\n" + cause

        def emitWarning(settings: OptimizerSettings): Boolean =
            match self:
            case MethodInlineInfoIncomplete(_, _, _, cause): cause.emitWarning(settings)
            case MethodInlineInfoMissing(_, _, _, Some(cause)): cause.emitWarning(settings)
            case MethodInlineInfoMissing(_, _, _, `None`): settings.optWarningNoInlineMissingBytecode
            case MethodInlineInfoError(_, _, _, cause): cause.emitWarning(settings)

    case class MethodInlineInfoIncomplete(declarationClass: InternalName, name: String, descriptor: String, cause: OptimizerWarning) extends CalleeInfoWarning
    case class MethodInlineInfoMissing(declarationClass: InternalName, name: String, descriptor: String, cause: Option[OptimizerWarning]) extends CalleeInfoWarning
    case class MethodInlineInfoError(declarationClass: InternalName, name: String, descriptor: String, cause: OptimizerWarning) extends CalleeInfoWarning

    sealed trait CannotInlineWarning extends OptimizerWarning:
        def calleeDeclarationClass: InternalName
        def name: String
        def descriptor: String

        def annotatedInline: Boolean
        """ Either the callee or the callsite is annotated @inline"""

        private def calleeMethodSig =
            OptimizerUtils.methodSignature(calleeDeclarationClass, name, descriptor)

        override def toString: String =
            annotWarn = if (annotatedInline): " is annotated @inline but" else: ""
            warning = s"{calleeMethodSig}{annotWarn} could not be inlined:\n"

            reason =
                match self:
                case CalleeNotFinal(_, _, _, _): s"The method is not final and may be overridden."
                case IllegalAccessInstructions(_, _, _, _, callsiteClass, instructions):
                    suffix = if (instructions.lengthCompare(1) > 0): "s" else: ""
                    s"The callee {calleeMethodSig} contains the instruction{suffix} {instructions.map(LogUtils.textify).mkString(", ")}" + s"\nthat would cause an IllegalAccessError when inlined into class {callsiteClass}."
                case IllegalAccessCheckFailed(_, _, _, _, callsiteClass, instruction, cause):
                    s"|Failed to check if {calleeMethodSig} can be safely inlined to {callsiteClass} without causing an IllegalAccessError.\n            |Checking failed for instruction {LogUtils.textify(instruction)}:\n            |{cause}"
                case MethodWithHandlerCalledOnNonEmptyStack(_, _, _, _, callsiteClass, callsiteName, callsiteDesc):
                    s"|The operand stack at the callsite in {OptimizerUtils.methodSignature(callsiteClass, callsiteName, callsiteDesc)} contains more values than the\n            |arguments expected by the callee {calleeMethodSig}. These values would be discarded\n            |when entering an exception handler declared in the inlined method."
                case SynchronizedMethod(_, _, _, _):
                    s"Method {calleeMethodSig} cannot be inlined because it is synchronized."
                case (_: NoBytecode):
                    s"Method {calleeMethodSig} cannot be inlined because it does not have any instructions, even though it is not abstract. The class may come from a signature jar file (such as a Bazel 'hjar')."
                case ResultingMethodTooLarge(_, _, _, _, callsiteClass, callsiteName, callsiteDesc):
                    s"The size of the callsite method {OptimizerUtils.methodSignature(callsiteClass, callsiteName, callsiteDesc)}\n           |would exceed the JVM method size limit after inlining {calleeMethodSig}.\n       ".stripMargin

            warning + reason

        def emitWarning(settings: OptimizerSettings): Boolean =
            settings.optWarningEmitAnyInlineFailed or annotatedInline and settings.optWarningEmitAtInlineFailed

    case class CalleeNotFinal(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean) extends CannotInlineWarning
    case class IllegalAccessInstructions(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean, callsiteClass: InternalName, instructions: List[AbstractInsnNode]) extends CannotInlineWarning
    case class IllegalAccessCheckFailed(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean, callsiteClass: InternalName, instruction: AbstractInsnNode, cause: OptimizerWarning) extends CannotInlineWarning
    case class MethodWithHandlerCalledOnNonEmptyStack(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean, callsiteClass: InternalName, callsiteName: String, callsiteDesc: String) extends CannotInlineWarning
    case class SynchronizedMethod(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean) extends CannotInlineWarning
    case class NoBytecode(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean) extends CannotInlineWarning
    case class ResultingMethodTooLarge(calleeDeclarationClass: InternalName, name: String, descriptor: String, annotatedInline: Boolean, callsiteClass: InternalName, callsiteName: String, callsiteDesc: String) extends CannotInlineWarning

    # TODO: this should be a subtype of CannotInlineWarning
    # but at the place where it's created (in findIllegalAccess) we don't have the necessary data (calleeName, calleeDescriptor).
    case object UnknownInvokeDynamicInstruction extends OptimizerWarning:
        override def toString =
            "The callee contains an InvokeDynamic instruction with an unknown bootstrap method (not a LambdaMetaFactory)."

        def emitWarning(settings: OptimizerSettings): Boolean = settings.optWarningEmitAnyInlineFailed

    sealed trait RewriteClosureApplyToClosureBodyFailed extends OptimizerWarning:
        """Used in `rewriteClosureApplyInvocations` when a closure apply callsite cannot be rewritten
           to the closure body method.
        """
        def pos: SourcePosition

        override def emitWarning(settings: OptimizerSettings): Boolean =
            match self:
            case RewriteClosureAccessCheckFailed(_, cause): cause.emitWarning(settings)
            case RewriteClosureIllegalAccess(_, _): settings.optWarningEmitAnyInlineFailed

        override def toString: String =
            match self:
            case RewriteClosureAccessCheckFailed(_, cause):
                s"Failed to rewrite the closure invocation to its implementation method:\n" + cause
            case RewriteClosureIllegalAccess(_, callsiteClass):
                s"The closure body invocation cannot be rewritten because the target method is not accessible in class {callsiteClass}."

    case class RewriteClosureAccessCheckFailed(pos: SourcePosition, cause: OptimizerWarning) extends RewriteClosureApplyToClosureBodyFailed
    case class RewriteClosureIllegalAccess(pos: SourcePosition, callsiteClass: InternalName) extends RewriteClosureApplyToClosureBodyFailed

    sealed trait ClassInlineInfoWarning extends OptimizerWarning:
        """Used in the InlineInfo of a ClassBType, when some issue occurred obtaining the inline information."""
        override def toString: String =
            match self:
            case NoInlineInfoAttribute(internalName):
                s"The Scala classfile {internalName} does not have a {InlineInfoAttribute.attributeName} attribute."
            case ClassNotFoundWhenBuildingInlineInfoFromSymbol(missingClass):
                s"Failed to build the inline information: {missingClass}"
            case UnknownScalaInlineInfoVersion(internalName, version):
                s"Cannot read {InlineInfoAttribute.attributeName} version {version} in classfile {internalName}. Use a more recent compiler."

        def emitWarning(settings: OptimizerSettings): Boolean =
            match self:
            case NoInlineInfoAttribute(_): settings.optWarningNoInlineMissingScalaInlineInfoAttr
            case ClassNotFoundWhenBuildingInlineInfoFromSymbol(cause): cause.emitWarning(settings)
            case UnknownScalaInlineInfoVersion(_, _): settings.optWarningNoInlineMissingScalaInlineInfoAttr

    case class NoInlineInfoAttribute(internalName: InternalName) extends ClassInlineInfoWarning
    case class ClassNotFoundWhenBuildingInlineInfoFromSymbol(missingClass: ClassNotFound) extends ClassInlineInfoWarning
    case class UnknownScalaInlineInfoVersion(internalName: InternalName, version: Int) extends ClassInlineInfoWarning
