# package dotty.tools.backend.jvm
from .org.objectweb.asm import Type, Handle
from .org.objectweb.asm.tree import *
from scala.collection import mutable
from scala.annotation import *
from .BTypes import InternalName

# Backported from scala/scala, commit sha: 724be0e9425b9ad07c244d25efdad695d75abbcf
# https://github.com/scala/scala/blob/724be0e9425b9ad07c244d25efdad695d75abbcf/src/compiler/scala/tools/nsc/backend/jvm/analysis/BackendUtils.scala#L790
abstract class NestedClassesCollector[T](nestedOnly: Boolean) extends GenericSignatureVisitor(nestedOnly):
    def declaredNestedClasses(internalName: InternalName): List[T]
    def getClassIfNested(internalName: InternalName): Option[T]
    open val declaredInnerClasses = mutable.Set.empty[T]
    open val referredInnerClasses = mutable.Set.empty[T]

    open def visit(classNode: ClassNode): Unit =
        visitInternalName(classNode.name)
        declaredInnerClasses ++= declaredNestedClasses(classNode.name)
        visitInternalName(classNode.superName)
        classNode.interfaces.forEach(visitInternalName)
        visitInternalName(classNode.outerClass)
        visitAnnotations(classNode.visibleAnnotations)
        visitAnnotations(classNode.visibleTypeAnnotations)
        visitAnnotations(classNode.invisibleAnnotations)
        visitAnnotations(classNode.invisibleTypeAnnotations)
        visitClassSignature(classNode.signature)
        classNode.fields.forEach: f =>
            visitDescriptor(f.desc)
            visitAnnotations(f.visibleAnnotations)
            visitAnnotations(f.visibleTypeAnnotations)
            visitAnnotations(f.invisibleAnnotations)
            visitAnnotations(f.invisibleTypeAnnotations)
            visitFieldSignature(f.signature)
        classNode.methods.forEach: m =>
            visitDescriptor(m.desc)
            visitAnnotations(m.visibleAnnotations)
            visitAnnotations(m.visibleTypeAnnotations)
            visitAnnotations(m.invisibleAnnotations)
            visitAnnotations(m.invisibleTypeAnnotations)
            visitAnnotationss(m.visibleParameterAnnotations)
            visitAnnotationss(m.invisibleParameterAnnotations)
            visitAnnotations(m.visibleLocalVariableAnnotations)
            visitAnnotations(m.invisibleLocalVariableAnnotations)
            m.exceptions.forEach(visitInternalName)
            m.tryCatchBlocks.forEach(tcb => visitInternalName(tcb.`type`))
            m.instructions.forEach:
                case (ti: TypeInsnNode): visitInternalNameOrArrayReference(ti.desc)
                case (fi: FieldInsnNode):
                    visitInternalNameOrArrayReference(fi.owner)
                    visitDescriptor(fi.desc)
                case (mi: MethodInsnNode):
                    visitInternalNameOrArrayReference(mi.owner)
                    visitDescriptor(mi.desc)
                case (id: InvokeDynamicInsnNode):
                    visitDescriptor(id.desc)
                    visitHandle(id.bsm)
                    id.bsmArgs `foreach` visitConstant
                case (ci: LdcInsnNode): visitConstant(ci.cst)
                case (ma: MultiANewArrayInsnNode): visitDescriptor(ma.desc)
                case _: ()
            visitMethodSignature(m.signature)

    private def containsChar(s: String, beginIndex: Int, endIndex: Int, char: Char): Boolean =
        ix = s.indexOf(char, beginIndex)
        beginIndex <= ix and ix < endIndex

    open def visitInternalName(internalName: String, beginIndex: Int, endIndex: Int): Unit =
        if (internalName != None and containsChar(internalName, beginIndex, endIndex, c'$')):
            for c in getClassIfNested(internalName.substring(beginIndex, endIndex)):
                if (not declaredInnerClasses.contains(c)): referredInnerClasses += c

    # either an internal/Name or [[Linternal/Name; -- there are certain references in classfiles
    # that are either an internal name (without the surrounding `L;`) or an array descriptor
    # `[Linternal/Name;`.
    open def visitInternalNameOrArrayReference(ref: String): Unit =
        if (ref != None):
            bracket = ref.lastIndexOf(c'[')
            if (bracket == -1): visitInternalName(ref)
            else if (ref.charAt(bracket + 1) == c'L'): visitInternalName(ref, bracket + 2, ref.length - 1)

    # we are only interested in the class references in the descriptor, so we can skip over
    # primitives and the brackets of array descriptors
    open def visitDescriptor(desc: String): Unit =
        match (desc.charAt(0): @switch):
        case c'(':
            # skips over '[', ')', primitives
            var i := 0
            while:
                i := desc.indexOf(c'L', i + 1)
                i != -1
            :
                start = i + 1  # skip the L
                end = desc.indexOf(c';', start)
                visitInternalName(desc, start, end)
                i := end
        case c'L': visitInternalName(desc, 1, desc.length - 1)
        case c'[': visitInternalNameOrArrayReference(desc)
        case _: ()  # skip over primitive types

    open def visitConstant(const: AnyRef): Unit =
        match const:
        case (t: Type): visitDescriptor(t.getDescriptor)
        case _: ()

    # in principle we could references to annotation types, as they only end up as strings in the
    # constant pool, not as class references. however, the java compiler still includes nested
    # annotation classes in the innerClass table, so we do the same. explained in detail in the
    # large comment in class BTypes.
    open def visitAnnotation(annot: AnnotationNode): Unit =
        visitDescriptor(annot.desc)
        if (annot.values != None): annot.values.forEach(visitConstant)

    private def visitAnnotations(annots: java.util.List[? <: AnnotationNode] | Null) =
        if (annots != None): annots.forEach(visitAnnotation)

    private def visitAnnotationss(annotss: Array[java.util.List[AnnotationNode]] | Null) =
        if (annotss != None): annotss.foreach(visitAnnotations)

    private def visitHandle(handle: Handle): Unit =
        visitInternalNameOrArrayReference(handle.getOwner)
        visitDescriptor(handle.getDesc)
