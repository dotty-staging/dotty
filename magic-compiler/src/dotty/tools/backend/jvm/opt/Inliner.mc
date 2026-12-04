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
# package opt
from .OptimizerCallGraph import Callsite, KnownCallsite
from .OptimizerWarning import CannotInlineWarning, IllegalAccessCheckFailed, IllegalAccessInstructions, MethodWithHandlerCalledOnNonEmptyStack, ResultingMethodTooLarge, UnknownInvokeDynamicInstruction
from .BTypes import ArrayBType, BType, ClassBType, PrimitiveBType
from scala.annotation import tailrec
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb import asm
from .org.objectweb.asm.Opcodes import *
from .org.objectweb.asm import Opcodes, Type
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import Value
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.analysis import *
from .AnalysisUtils import LambdaMetaFactoryCall
from .BCodeUtils import *

abstract class Inliner:
    def inlineCallsites(method: MethodNode, toInline: Iterable[MethodInsnNode]): Unit

object Inliner:
    @tailrec def classIsAccessible(accessed: BType, `from`: ClassBType): Boolean =
        """Check if a type is accessible to some class, as defined in JVMS 5.4.4.
           (A1) C is public
           (A2) C and D are members of the same run-time package
        """
        match (accessed: @unchecked):
        # TODO: A2 requires "same run-time package", which seems to be package + classloader (JVMS 5.3.). is the below ok?
        case (c: ClassBType): c.isPublic or c.packageInternalName == `from`.packageInternalName
        case (a: ArrayBType): classIsAccessible(a.elementType, `from`)
        case (_: PrimitiveBType): True

    def memberIsAccessible(memberFlags: Int, memberDeclClass: ClassBType, memberRefClass: ClassBType, `from`: ClassBType): Boolean =
        """Check if a member reference is accessible from the `destinationClass`, as defined in the
           JVMS 5.4.4. Note that the class name in a field / method reference is not necessarily the
           class in which the member is declared:

           class A { def f = 0 }; class B extends A { f }

           The INVOKEVIRTUAL instruction uses a method reference "B.f ()I". Therefore this method has
           two parameters:

           @param memberDeclClass The class in which the member is declared (A)
           @param memberRefClass  The class used in the member reference (B)

                                  (B0) JVMS 5.4.3.2 / 5.4.3.3: when resolving a member of class C in D, the class C is resolved
                                  first. According to 5.4.3.1, this requires C to be accessible in D.

                                  JVMS 5.4.4 summary: A field or method R is accessible to a class D (destinationClass) iff
                                  (B1) R is public
                                  (B2) R is protected, declared in C (memberDeclClass) and D is a subclass of C.
                                  If R is not static, R must contain a symbolic reference to a class T (memberRefClass),
                                  such that T is either a subclass of D, a superclass of D, or D itself.
                                  Also (P) needs to be satisfied.
                                  (B3) R is either protected or has default access and declared by a class in the same
                                  run-time package as D.
                                  If R is protected, also (P) needs to be satisfied.
                                  (B4) R is private and is declared in D.

                                  (P) When accessing a protected instance member, the target object on the stack (the receiver)
                                  has to be a subtype of D (destinationClass). This is enforced by classfile verification
                                  (https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.10.1.8).

                                  TODO: we cannot currently implement (P) because we don't have the necessary information
                                  available. Once we have a type propagation analysis implemented, we can extract the receiver
                                  type from there (https://github.com/scala-opt/scala/issues/13).
        """
        # TODO: B3 requires "same run-time package", which seems to be package + classloader (JVMS 5.3.). is the below ok?
        def samePackageAsDestination = memberDeclClass.packageInternalName == `from`.packageInternalName
        def targetObjectConformsToDestinationClass = False  # needs type propagation analysis, see above

        def memberIsAccessibleImpl =
            key = (ACC_PUBLIC | ACC_PROTECTED | ACC_PRIVATE) & memberFlags
            match key:
            case ACC_PUBLIC: #[ B1 ]# True
            case ACC_PROTECTED:  # B2
                isStatic = (ACC_STATIC & memberFlags) != 0

                condB2 =
                    `from`.isSubtypeOf(memberDeclClass)
                    and (isStatic or memberRefClass.isSubtypeOf(`from`) or `from`.isSubtypeOf(memberRefClass))

                (condB2 or samePackageAsDestination #[ B3 (protected) ]#) and (isStatic or targetObjectConformsToDestinationClass)  # (P)
            case 0: #[ B3 (default access) ]# samePackageAsDestination
            case ACC_PRIVATE: #[ B4 ]# memberDeclClass == `from`

        classIsAccessible(memberDeclClass, `from`) and memberIsAccessibleImpl  # B0
