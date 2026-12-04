# package dotty.tools.dotc.semanticdb.internal
trait SemanticdbGeneratedEnum extends Any, Product, Serializable:
    type EnumType <: SemanticdbGeneratedEnum
    def value: Int
    def index: Int
    def name: String
    override open def toString = name
    open def isUnrecognized: Boolean = False
