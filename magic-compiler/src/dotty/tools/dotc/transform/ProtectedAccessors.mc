# package dotty.tools.dotc
# package transform
from .ast.tpd import *
from .core.Contexts import *
from .core.NameKinds import *
from .core.Symbols import *
from .core.Flags import *
from .core.Decorators import *
from .core.Names import TermName
from .MegaPhase import MiniPhase
from .config.Printers import transforms
from .dotty.tools.dotc.util import Property

object ProtectedAccessors:
    """ Add accessors for all protected accesses. An accessor is needed if
        according to the rules of the JVM a protected class member is not accessible
        from the point of access, but is accessible if the access is from an enclosing
        class. In this point a public access method is placed in that enclosing class.
    """
    val name: String = "protectedAccessors"
    val description: String = "add accessors for protected members"

    def insideBoundaryOf(sym: Symbol)(using Context): Boolean =
        """ Is the current context's owner inside the access boundary established by `sym`?"""
        if (sym.`is`(JavaDefined)): ctx.owner.enclosingPackageClass == sym.enclosingPackageClass
        else:
            # For Scala-defined symbols we currently allow private and protected accesses
            # from inner packages, and compensate by widening accessibility of such symbols to public.
            # It would be good if we could revisit this at some point.
            boundary = sym.accessBoundary(sym.enclosingPackageClass)
            ctx.owner.isContainedIn(boundary) or ctx.owner.isContainedIn(boundary.linkedClass)

    def needsAccessorIfNotInSubclass(sym: Symbol)(using Context): Boolean =
        """ Do we need a protected accessor if the current context's owner
            is not in a subclass or subtrait of `sym`?
        """
        sym.`is`(Protected) and not sym.hasPublicInBinary and not sym.owner.`is`(Trait)
        and #[ trait methods need to be handled specially, are currently always public ]# not insideBoundaryOf(sym)

    def needsAccessorIsSubclass(sym: Symbol)(using Context): Boolean =
        ctx.owner.enclosingClass.derivesFrom(sym.protectedOwner)

    def needsAccessor(tree: Tree)(using Context): Boolean =
        """ Do we need a protected accessor for accessing tree.symbol from the current context's owner?"""
        match tree:
        # Cheap checks first! Only fetch the symbol if it may actually be needed
        case (_: Select) | (_: Ident) if tree.isTerm:
            sym = tree.symbol
            needsAccessorIfNotInSubclass(sym) and not needsAccessorIsSubclass(sym)
        case _: False

open class ProtectedAccessors extends MiniPhase:
    override open def phaseName: String = ProtectedAccessors.name
    override open def description: String = ProtectedAccessors.description
    private val AccessorsKey = new Property.Key[Accessors]
    private def accessors(using Context): Accessors = ctx.property(AccessorsKey).get

    override open def prepareForUnit(tree: Tree)(using Context): Context =
        ctx.fresh.setProperty(AccessorsKey, new Accessors)

    private class Accessors extends AccessProxies:
        val insert: Insert =
            new Insert:
                def accessorNameOf(name: TermName, site: Symbol)(using Context): TermName =
                    ProtectedAccessorName(name)

                def needsAccessor(refTree: RefTree | Apply | TypeApply)(using Context) =
                    ProtectedAccessors.needsAccessor(refTree)

                override def ifNoHost(reference: RefTree)(using Context): Tree =
                    curCls = ctx.owner.enclosingClass
                    transforms.println(i"{curCls.ownersIterator.toList}%, %")
                    report.error(
                        em"illegal access to protected {reference.symbol.showLocated} from {curCls}",
                        reference.srcPos
                    )
                    reference

    override open def transformIdent(tree: Ident)(using Context): Tree =
        accessors.insert.accessorIfNeeded(tree)

    override open def transformSelect(tree: Select)(using Context): Tree =
        accessors.insert.accessorIfNeeded(tree)

    override open def transformAssign(tree: Assign)(using Context): Tree =
        match tree.lhs:
        case (lhs: RefTree) if lhs.name.`is`(ProtectedAccessorName):
            cpy.Apply(tree)(accessors.insert.useSetter(lhs), tree.rhs :: Nil)
        case _: tree

    override open def transformTemplate(tree: Template)(using Context): Tree =
        cpy.Template(tree)(body = accessors.addAccessorDefs(tree.symbol.owner, tree.body))
