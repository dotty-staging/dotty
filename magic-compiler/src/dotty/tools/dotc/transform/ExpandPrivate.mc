# package dotty.tools.dotc
# package transform
from .core import *
from .dotty.tools.dotc.core.DenotTransformers import IdentityDenotTransformer
from .Contexts import *
from .Symbols import *
from .Flags import *
from .SymDenotations import *
from .Decorators import *
from .MegaPhase import *
from java.io.File import separatorChar
from .ValueClasses import *

open class ExpandPrivate extends MiniPhase, IdentityDenotTransformer:
    """ Make private term members that are accessed from another class
        non-private by resetting the Private flag and expanding their name.

        Make private accessor in value class not-private. This is necessary to unbox
        the value class when accessing it from separate compilation units

        Make non-private any private parameter forwarders that forward to an inherited
        public or protected parameter accessor with the same name as the forwarder.
        This is necessary since private methods are not allowed to have the same name
        as inherited public ones.

        (See discussion in https://github.com/scala/scala3/pull/784
        and https://github.com/scala/scala3/issues/783)

        Also, make non-private any private constructor that is annotated with `@publicInBinary`.
        (See SIP-52)
    """
    private val thisPhase: {self} = self
    from .ast.tpd import *
    override open def phaseName: String = ExpandPrivate.name
    override open def description: String = ExpandPrivate.description
    # This phase moves methods around (in infotransform) so it may need to make other methods public
    override open def runsAfter: Set[String] = Set(MoveStatics.name)
    override open def changesMembers: Boolean = True  # the phase introduces new members with mangled names

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case (t: DefDef):
            sym = t.symbol

            def hasWeakerAccess(other: Symbol) =
                # public > protected > /* default */ > private
                if (sym.`is`(Private)): other.`is`(Private)
                else if (sym.`is`(Protected)): other.isOneOf(Protected | Private)
                else: True
                # sym is public

            fail = sym.allOverriddenSymbols.findSymbol(x => not hasWeakerAccess(x))
            if (fail.exists):
                assert(
                    False,
                    i"{sym.showFullName}: {sym.info} has weaker access than superclass method {fail.showFullName}: {fail.info}"
                )
        case _: ()

    private def isVCPrivateParamAccessor(d: SymDenotation)(using Context) =
        d.isTerm and d.isAllOf(PrivateParamAccessor) and isDerivedValueClass(d.owner)

    private def ensurePrivateAccessible(tree: Ident | Select)(using Context) =
        """ Make private terms accessed from different classes non-private.
            Note: this happens also for accesses between class and linked module class.
            If we change the scheme at one point to make static module class computations
            static members of the companion class, we should tighten the condition below.
        """
        d = tree.symbol.denot
        if (isVCPrivateParamAccessor(d)): d.ensureNotPrivate.installAfter(thisPhase)
        else if (d.`is`(PrivateTerm) and not d.owner.`is`(Package) and d.owner != ctx.owner.lexicallyEnclosingClass):
            # Paths `p1` and `p2` are similar if they have a common suffix that follows
            # possibly different directory paths. That is, their common suffix extends
            # in both cases either to the start of the path or to a file separator character.
            # TODO: should we test absolute paths instead?
            def isSimilar(p1: String, p2: String): Boolean =
                var i := p1.length - 1
                var j := p2.length - 1
                while (i >= 0 and j >= 0 and p1(i) == p2(j) and p1(i) != separatorChar):
                    i -= 1
                    j -= 1
                (i < 0 or p1(i) == separatorChar) and (j < 0 or p2(j) == separatorChar)

            accessOK =
                # @publicInBinary members are designed to be accessed
                # across compilation units (e.g. when inlined). See SIP-52.
                # e.g. erased isInstanceOf singleton is a reference test
                d.hasPublicInBinary or tree.span.exists and tree.span.isSynthetic
                or d.symbol.source.exists and ctx.owner.source.exists and isSimilar(d.symbol.source.path, ctx.owner.source.path)

            assert(
                accessOK,
                s"private {d.symbol.showLocated} in {d.symbol.source} accessed from {ctx.owner.showLocated} in {ctx.owner.source}"
            )
            d.ensureNotPrivate.installAfter(thisPhase)

    override open def transformIdent(tree: Ident)(using Context): Ident =
        ensurePrivateAccessible(tree)
        tree

    override open def transformSelect(tree: Select)(using Context): Select =
        ensurePrivateAccessible(tree)
        tree

    override open def transformDefDef(tree: DefDef)(using Context): DefDef =
        sym = tree.symbol
        match tree.rhs:
        case _ if sym.isConstructor and sym.hasPublicInBinary: sym.ensureNotPrivate.installAfter(thisPhase)
        case Apply(Select(_: Super, _) as sel, _) if sym.isAllOf(PrivateParamAccessor) and sel.symbol.`is`(ParamAccessor) and sym.name == sel.symbol.name:
            sym.ensureNotPrivate.installAfter(thisPhase)
        case _: if (isVCPrivateParamAccessor(sym)): sym.ensureNotPrivate.installAfter(thisPhase)
        tree

object ExpandPrivate:
    val name: String = "expandPrivate"
    val description: String = "widen private definitions accessed from nested classes"
