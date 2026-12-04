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

# package dotty.tools.backend.jvm.opt
from .OptimizerWarning import ClassNotFoundWhenBuildingInlineInfoFromSymbol, NoInlineInfoAttribute
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.opt import BCodeRepository, OptimizerWarning
from .dotty.tools.backend.jvm.opt.OptimizerWarning import ClassNotFound, NoClassBTypeInfo
from .dotty.tools.backend.jvm import *
from .dotty.tools.backend.jvm.BTypes import ArrayBType, BOOL, BType, BYTE, CHAR, ClassBType, DOUBLE, FLOAT, INT, LONG, SHORT, UNIT
from .dotty.tools.dotc.core.StdNames import nme
from scala.annotation import switch, unused
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb.asm import Opcodes
from .org.objectweb.asm.tree import ClassNode, InnerClassNode, ModuleNode

open class BTypesFromClassfile(byteCodeRepository: BCodeRepository, cache: ClassBType.Cache) extends InlineInfoLoader:
    open def bTypeForDescriptorOrInternalNameFromClassfile(descOrIntN: String): Either[OptimizerWarning, BType] =
        """Obtain the BType for a type descriptor or internal name. For class descriptors, the ClassBType
           is constructed by parsing the corresponding classfile.

           Some JVM operations use either a full descriptor or only an internal name. Example:
             ANEWARRAY java/lang/String    // a new array of strings (internal name for the String class)
             ANEWARRAY [Ljava/lang/String; // a new array of arrays of string (full descriptor for the String class)

           This method supports both descriptors and internal names.
        """
        match (descOrIntN(0): @switch):
        case c'[': bTypeForDescriptorFromClassfile(descOrIntN.substring(1)).map(ArrayBType.apply)
        case c'L' if descOrIntN.last == c';': bTypeForDescriptorFromClassfile(descOrIntN)
        case _: classBTypeFromParsedClassfile(descOrIntN)

    open def bTypeForDescriptorFromClassfile(desc: String): Either[OptimizerWarning, BType] =
        match (desc(0): @switch):
        case c'V': Right(UNIT)
        case c'Z': Right(BOOL)
        case c'C': Right(CHAR)
        case c'B': Right(BYTE)
        case c'S': Right(SHORT)
        case c'I': Right(INT)
        case c'F': Right(FLOAT)
        case c'J': Right(LONG)
        case c'D': Right(DOUBLE)
        case c'[': bTypeForDescriptorFromClassfile(desc.substring(1)).map(ArrayBType.apply)
        case c'L':
            if desc.last == c';': classBTypeFromParsedClassfile(desc.substring(1, desc.length - 1))
            else: raise new IllegalArgumentException(s"Invalid class-like descriptor: {desc}")
        case _: raise new IllegalArgumentException(s"Not a descriptor: {desc}")

    open def classBTypeFromParsedClassfile(internalName: InternalName): Either[OptimizerWarning, ClassBType] =
        """Parse the classfile for `internalName` and construct the BTypes.ClassBType. If the classfile cannot
           be found in the `byteCodeRepository`, the `info` of the resulting ClassBType is undefined.
        """
        cache(internalName): _ =>
            match byteCodeRepository.classNode(internalName):
            case Left(msg): Left(NoClassBTypeInfo(msg))
            case Right(c, m): computeClassInfoFromClassNode(c, m)

    open def classBTypeFromClassNode(classNode: ClassNode, moduleNode: Option[ModuleNode]): Either[OptimizerWarning, ClassBType] =
        """Construct the BTypes.ClassBType for a parsed classfile."""
        cache(classNode.name)(_ => computeClassInfoFromClassNode(classNode, moduleNode))

    private def computeClassInfoFromClassNode(classNode: ClassNode, moduleNode: Option[ModuleNode]): Either[OptimizerWarning, ClassInfo] =
        superClass =
            match classNode.superName:
            case None:
                assert(
                    classNode.name == ClassBType.javaLangObjectInternalName,
                    s"class with missing super type: {classNode.name}"
                )
                Right(`None`)
            case superName: classBTypeFromParsedClassfile(superName).map(Some.apply)

        flags = classNode.access

        #[
         * Find all nested classes of classNode. The innerClasses attribute contains all nested classes
         * that are declared inside classNode or used in the bytecode of classNode. So some of them are
         * nested in some other class than classNode, and we need to filter them.
         *
         * For member classes, innerClassNode.outerName is defined, so we compare that to classNode.name.
         *
         * For local and anonymous classes, innerClassNode.outerName is null. Such classes are required
         * to have an EnclosingMethod attribute declaring the outer class. So we keep those local and
         * anonymous classes whose outerClass is classNode.name.
        ]#
        def nestedInCurrentClass(innerClassNode: InnerClassNode): Either[OptimizerWarning, Boolean] =
            if innerClassNode.outerName != None and innerClassNode.outerName == classNode.name: Right(True)
            else if innerClassNode.outerName == None:
                byteCodeRepository.classNode(innerClassNode.name).map:
                    case (classNodeForInnerClass, _): classNodeForInnerClass.outerClass == classNode.name
            else: Right(False)

        def collect(it: Iterator[Either[OptimizerWarning, ClassBType]]): Either[OptimizerWarning, List[ClassBType]] =
            it.foldLeft(Right(Nil).asInstanceOf[Either[OptimizerWarning, List[ClassBType]]]):
                case (Right(xs), Right(x)): Right(x :: xs)
                case (Left(l), _): Left(l)
                case (_, Left(l)): Left(l)
            .map(_.reverse)

        def nestedClasses: Either[OptimizerWarning, List[ClassBType]] =
            collect:
                classNode.innerClasses.asScala.iterator.collect:
                    Function.unlift: i =>
                        match nestedInCurrentClass(i):
                        case Left(l): Some(Left(l))
                        case Right(False): `None`
                        case Right(True): Some(classBTypeFromParsedClassfile(i.name))

        # if classNode is a nested class, it has an innerClass attribute for itself. in this
        # case we build the NestedInfo.
        def nestedInfo =
            match classNode.innerClasses.asScala.find(_.name == classNode.name):
            case Some(innerEntry):
                enclosingClass =
                    if (innerEntry.outerName != None):
                        # if classNode is a member class, the outerName is non-null
                        classBTypeFromParsedClassfile(innerEntry.outerName)
                    else:
                        # for anonymous or local classes, the outerName is null, but the enclosing class is
                        # stored in the EnclosingMethod attribute (which ASM encodes in classNode.outerClass).
                        classBTypeFromParsedClassfile(classNode.outerClass)

                staticFlag = (innerEntry.access & Opcodes.ACC_STATIC) != 0
                enclosingClass.map: ec =>
                    Some(NestedInfo(ec, Option(innerEntry.outerName), Option(innerEntry.innerName), staticFlag))
            case `None`: Right(`None`)

        interfaces = collect(classNode.interfaces.asScala.iterator.map(classBTypeFromParsedClassfile))
        match (superClass, interfaces, nestedClasses, nestedInfo):
        case (Right(sc), Right(_ as `is`), Right(ncs), Right(ni)):
            Right(ClassInfo(sc, `is`, flags, ncs, ni, inlineInfoFromClassfile(classNode, moduleNode)))
        case (Left(l), _, _, _): Left(l)
        case (_, Left(l), _, _): Left(l)
        case (_, _, Left(l), _): Left(l)
        case (_, _, _, Left(l)): Left(l)

    open def loadInlineInfoFor(name: InternalName): InlineInfo =
        if OptimizerUtils.isSCoverage(name): InlineInfo.empty
        else:
            match byteCodeRepository.classNode(name):
            case Right(classNode, moduleNode): inlineInfoFromClassfile(classNode, moduleNode)
            case Left(missingClass):
                InlineInfo.empty.copy(warning = Some(ClassNotFoundWhenBuildingInlineInfoFromSymbol(missingClass)))

    private def inlineInfoFromClassfile(classNode: ClassNode, moduleNode: Option[ModuleNode]): InlineInfo =
        """Build the InlineInfo for a class. For Scala classes, the information is stored in the
           inline info attribute. If the attribute is missing, the InlineInfo is built using the
           metadata available in the classfile (ACC_FINAL flags, etc.).
        """
        def fromClassfileAttribute: Option[InlineInfo] =
            if (classNode.attrs == None): `None`
            else:
                classNode.attrs.asScala.collectFirst:
                    case (a: InlineInfoAttribute): a.inlineInfo

        def fromClassfileWithoutAttribute =
            warning =
                isScala =
                    classNode.attrs != None
                    and classNode.attrs.asScala.exists(a => a.`type` == nme.ScalaATTR.toString or a.`type` == nme.ScalaSignatureATTR.toString)

                if (isScala): Some(NoInlineInfoAttribute(classNode.name)) else: `None`

            # when building MethodInlineInfos for the members of a ClassSymbol, we exclude those methods
            # in scalaPrimitives. This is necessary because some of them have non-erased types, which would
            # require special handling. Excluding is OK because they are never inlined.
            # Here we are parsing from a classfile and we don't need to do anything special. Many of these
            # primitives don't even exist, for example Any.isInstanceOf.
            methodInfos = new mutable.TreeMap[(String, String), MethodInlineInfo]
            isFinalClass = BCodeUtils.isFinalClass(classNode)
            classNode.methods.forEach: methodNode =>
                info = MethodInlineInfo(effectivelyFinal = isFinalClass or BCodeUtils.isFinalMethod(methodNode))
                methodInfos((methodNode.name, methodNode.desc)) := info
            # We only want an approximation of SAMs for inlining heuristics, no need to check FunctionalInterface annotations or such
            abstractMethods = classNode.methods.asScala.filter(m => (m.access & Opcodes.ACC_ABSTRACT) != 0)

            sam =
                if abstractMethods.size == 1: Some(abstractMethods.head.name + abstractMethods.head.desc)
                else: `None`

            # No module => always accessible
            isAccessible =
                moduleNode.forall: m =>
                    nodePackageName = classNode.name.substring(0, classNode.name.lastIndexOf(c'/'))
                    m.exports.asScala.exists: e =>
                        (e.modules == None or e.modules.size == 0) and e.packaze == nodePackageName

            InlineInfo(isFinalClass, sam, methodInfos, warning, isAccessible)

        fromClassfileAttribute.getOrElse(fromClassfileWithoutAttribute)
