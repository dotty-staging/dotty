# package dotty
from java.lang.reflect import Modifier
from scala.jdk.CollectionConverters import *
from .org.objectweb import asm
from .org.objectweb.asm import *
from .org.objectweb.asm.tree import *

sealed trait AsmNode[+T]:
    def node: T
    def access: Int
    def desc: String
    def name: String
    def signature: String
    def attrs: List[Attribute]
    def visibleAnnotations: List[AnnotationNode]
    def invisibleAnnotations: List[AnnotationNode]
    def characteristics: String = "%15s %-30s%s%s".format(name, desc, accessString, sigString)
    def erasedCharacteristics: String = "%15s %-30s%s".format(name, desc, accessString)
    private def accessString = if (access == 0): "" else: " " + Modifier.toString(access)
    private def sigString = if (signature == None): "" else: " " + signature
    override def toString: String = characteristics

object AsmNode:
    type AsmMethod = AsmNode[MethodNode]
    type AsmField = AsmNode[FieldNode]
    type AsmMember = AsmNode[?]

    extension (node: ClassNode):
        def fieldsAndMethods: List[AsmMember] =
            val xs: List[AsmMember] =
                node.methods.asScala.toList.map(x => AsmNode(x)) ++ node.fields.asScala.toList.map(x => AsmNode(x))

            xs `sortBy` (_.characteristics)

    class AsmMethodNode(val node: MethodNode) extends AsmNode[MethodNode]:
        def access: Int = node.access
        def desc: String = node.desc
        open def name: String = node.name
        open def signature: String = node.signature
        def attrs: List[Attribute] = node.attrs.asScala.toList
        def visibleAnnotations: List[AnnotationNode] = node.visibleAnnotations.asScala.toList
        def invisibleAnnotations: List[AnnotationNode] = node.invisibleAnnotations.asScala.toList

    class AsmFieldNode(val node: FieldNode) extends AsmNode[FieldNode]:
        def access: Int = node.access
        def desc: String = node.desc
        open def name: String = node.name
        open def signature: String = node.signature
        def attrs: List[Attribute] = node.attrs.asScala.toList
        def visibleAnnotations: List[AnnotationNode] = node.visibleAnnotations.asScala.toList
        def invisibleAnnotations: List[AnnotationNode] = node.invisibleAnnotations.asScala.toList

    def apply(node: MethodNode): AsmMethodNode = new AsmMethodNode(node)
    def apply(node: FieldNode): AsmFieldNode = new AsmFieldNode(node)
