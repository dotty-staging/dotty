# package dotty.tools.dotc
# package transform
from .core import *
from .MegaPhase import *
from .Contexts import *
from .Flags import *
from .Symbols import *
from .Decorators import *
from .DenotTransformers import *
from .Names import *
from .NameOps import *
from .NameKinds import *
from .NullOpsDecorator import *
from .ResolveSuper import *
from .reporting.messages import IllegalSuperAccessor

open class ResolveSuper extends MiniPhase, IdentityDenotTransformer:
    """ This phase implements super accessors in classes that need them.

        For every trait M directly implemented by the class (see SymUtils.mixin), in
        reverse linearization order, add the following definitions to C:

        For every superAccessor `<mods> def super$f[Ts](ps1)...(psN): U` in M:

        ```
             <mods> def super$f[Ts](ps1)...(psN): U = super[S].f[Ts](ps1)...(psN)
        ```

        where `S` is the superclass of `M` in the linearization of `C`.

        This is the first part of what was the mixin phase. It is complemented by
        Mixin, which runs after erasure.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = ResolveSuper.name
    override open def description: String = ResolveSuper.description
    override open def runsAfter: Set[String] = Set(ElimByName.name, #[ verified empirically, need to figure out what the reason is. ]# PruneErasedDefs.name)  # Erased decls make `isCurrent` work incorrectly
    override open def changesMembers: Boolean = True  # the phase adds super accessors

    override open def transformTemplate(impl: Template)(using Context): Template =
        cls = impl.symbol.owner.asClass
        ops = new MixinOps(cls, thisPhase)
        from .ops import *

        def superAccessors(mixin: ClassSymbol): List[Tree] =
            mixin.info.decls.filter(_.isSuperAccessor).traverse: superAcc =>
                yield:
                    util.Stats.record("super accessors")
                    fwd = mkForwarderSym(superAcc.asTerm)
                    DefDef(
                        fwd,
                        forwarderRhsFn(rebindSuper(cls, superAcc)).andThen(_.etaExpandCFT(using ctx.withOwner(fwd)))
                    )

        overrides = mixins.flatMap(superAccessors)
        cpy.Template(impl)(body = overrides ::: impl.body)

    override open def transformDefDef(ddef: DefDef)(using Context): Tree =
        meth = ddef.symbol.asTerm
        if (meth.isSuperAccessor and not meth.`is`(Deferred)):
            assert(ddef.rhs.isEmpty, ddef.symbol)
            cls = meth.owner.asClass
            ops = new MixinOps(cls, thisPhase)
            from .ops import *
            DefDef(meth, forwarderRhsFn(rebindSuper(cls, meth)))
        else: ddef

object ResolveSuper:
    val name: String = "resolveSuper"
    val description: String = "implement super accessors"

    def rebindSuper(base: Symbol, acc: Symbol)(using Context): Symbol =
        """ Returns the symbol that is accessed by a super-accessor in a mixin composition.

            @param base       The class in which everything is mixed together
            @param acc        The symbol statically referred to by the superaccessor in the trait
        """
        var bcs := base.info.baseClasses.dropWhile(acc.owner != _).tail
        var sym: Symbol := NoSymbol

        def decomposeSuperName(superName: Name): (Name, TypeName) =
            match superName.unexpandedName:
            case SuperAccessorName(ExpandPrefixName(name, mixName)): (name, mixName.toTypeName)
            case SuperAccessorName(name): (name, EmptyTypeName)

        val (memberName, mix) = decomposeSuperName(acc.name.unexpandedName)
        targetName = if acc.name == acc.targetName: memberName else: decomposeSuperName(acc.targetName)._1
        report.debuglog:
            i"starting rebindsuper from {base} of {acc.showLocated}: {acc.info} in {bcs}, name = {memberName}"
        while (bcs.nonEmpty and sym == NoSymbol):
            other =
                bcs.head.info.nonPrivateDecl(memberName).filterWithPredicate(denot => mix.isEmpty or denot.symbol.owner.name == mix).matchingDenotation(
                    base.thisType,
                    base.thisType.memberInfo(acc),
                    targetName
                )

            report.debuglog(i"rebindsuper {bcs.head} {other} deferred = {other.symbol.`is`(Deferred)}")
            if other.exists and not other.symbol.`is`(Deferred):
                sym := other.symbol
                # Having a matching denotation is not enough: it should also be a subtype
                # of the superaccessor's type, see i5433.scala for an example where this matters
                otherTp = other.asSeenFrom(base.thisType).info
                accTp = acc.asSeenFrom(base.thisType).info
                if not otherTp.overrides(accTp, matchLoosely = True):
                    report.error(
                        IllegalSuperAccessor(base, memberName, targetName, acc, accTp, other.symbol, otherTp),
                        base.srcPos
                    )
            bcs := bcs.tail
        if sym.`is`(Accessor):
            report.error(
                em"parent {acc.owner} has a super call which binds to the value {sym.showFullName}. Super calls can only target methods.",
                base
            )
        sym.orElse:
            originalName = acc.name.asTermName.originalOfSuperAccessorName
            report.error(
                em"Member method {originalName.debugString} of mixin {acc.owner} is missing a concrete super implementation in {base}.",
                base.srcPos
            )
            acc
