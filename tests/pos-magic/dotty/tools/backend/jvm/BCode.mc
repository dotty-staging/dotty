# package dotty.tools.backend.jvm
from dotty.tools.dotc.ast.tpd import TypeDef
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.backend import ScalaPrimitives
from org.objectweb.asm.tree import ClassNode

class BCode(knownBTypes: KnownBTypes, bTypeLoader: BTypeLoader, primitives: ScalaPrimitives, callGraph: CallGraph):
    """ Interface to the series of `BCode*` traits."""
    private object impl extends BCodeIdiomatic(callGraph), BCodeSkelBuilder(knownBTypes), BCodeHelpers(bTypeLoader), BCodeBodyBuilder(primitives), BCodeSyncAndTry
    # The non-mirror builder cannot be shared as it includes per-class mutable state that is not reset
    private val mirrorBuilder = new impl.JMirrorBuilder

    def genClassNode(typeDef: TypeDef)(using Context): ClassNode =
        new impl.SyncAndTryBuilder.genPlainClass(typeDef)
    """ Generates a ClassNode for the given type definition."""

    def genMirrorClassNode(typeDef: TypeDef)(using Context): Option[ClassNode] =
        Option(mirrorBuilder.genMirrorClassIfNeeded(typeDef.symbol))
    """ Generates a mirror ClassNode for the given type definition, if necessary."""

    def classBTypeCache(): ClassBType.Cache = bTypeLoader.cache
    """ Gets the cache for ClassBTypes used by the bytecode generator."""
