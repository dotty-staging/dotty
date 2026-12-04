# package dotty.tools.dotc.semanticdb.internal
trait SemanticdbUnrecognizedEnum extends SemanticdbGeneratedEnum:
    open def name = "UNRECOGNIZED"
    open def index = -1
    override def isUnrecognized: Boolean = True
