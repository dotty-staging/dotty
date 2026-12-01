# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.Symbols import Symbol
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from scala.collection import mutable
from java.util import IdentityHashMap

object CollectNullableFields:
    val name: String = "collectNullableFields"
    val description: String = "collect fields that can be nulled out after use in lazy initialization"

open class CollectNullableFields extends MiniPhase:
    """ Collect fields that can be nulled out after use in lazy initialization.

        This information is used during lazy val transformation to assign null to private
        fields that are only used within a lazy val initializer. This is not just an optimization,
        but is needed for correctness to prevent memory leaks. E.g.

        ```scala
        class TestByNameLazy(byNameMsg: => String) {
          lazy val byLazyValMsg = byNameMsg
        }
        ```

        Here `byNameMsg` should be null out once `byLazyValMsg` is
        initialised.

        A field is nullable if all the conditions below hold:
          - belongs to a non trait-class
          - is private[this]
          - is not lazy
          - its type is nullable after erasure
          - is only used in a lazy val initializer
          - defined in the same class as the lazy val
    """
    from .tpd import *
    override open def phaseName: String = CollectNullableFields.name
    override open def description: String = CollectNullableFields.description

    override open def runsAfter: Set[String] = Set(ElimByName.name)
    """ Running after `ElimByName` to see by names as nullable types."""

    private sealed trait FieldInfo
    private case object NotNullable extends FieldInfo
    private case class Nullable(by: Symbol) extends FieldInfo

    private val nullability = new mutable.LinkedHashMap[Symbol, FieldInfo]
    """ Whether or not a field is nullable"""

    private def recordUse(tree: Tree)(using Context): Tree =
        sym = tree.symbol

        # We need `isNullableClassAfterErasure` and not `isNullable` because
        # we care about the values as present in the JVM.
        isNullablePrivateField =
            sym.isField and not sym.isOneOf(Lazy | Erased) and not sym.owner.`is`(Trait) and sym.initial.isAllOf(PrivateLocal)
            and sym.info.widenDealias.typeSymbol.isNullableClassAfterErasure

        if (isNullablePrivateField):
            match nullability.get(sym):
            case Some(Nullable(_ as `from`)) if `from` != ctx.owner: #[ used in multiple lazy val initializers ]# nullability.put(sym, NotNullable)
            case `None`:  # not in the map
                val `from` = ctx.owner

                isNullable =
                    `from`.`is`(Lazy, butNot = Module) and #[ is lazy val ]# `from`.owner.isClass and #[ is field ]# `from`.owner.eq(sym.owner)
                # is lazy val and field defined in the same class

                info = if (isNullable): Nullable(`from`) else: NotNullable
                nullability.put(sym, info)
            case _: ()
            # Do nothing for:
            #  - NotNullable
            #  - Nullable(ctx.owner)
        tree

    override open def transformIdent(tree: Ident)(using Context): Tree = recordUse(tree)
    override open def transformSelect(tree: Select)(using Context): Tree = recordUse(tree)

    open def lazyValNullables(using Context): IdentityHashMap[Symbol, mutable.ListBuffer[Symbol]] =
        """ Map lazy values to the fields they should null after initialization."""
        result = new IdentityHashMap[Symbol, mutable.ListBuffer[Symbol]]
        nullability.foreach:
            case (sym, Nullable(_ as `from`)):
                bldr = result.computeIfAbsent(`from`, _ => new mutable.ListBuffer).nn
                bldr += sym
            case _: ()
        result
