# package dotty.tools.dotc
# package transform
from .core import *
from .Decorators import *
from .Symbols import *
from .Types import *
from .Contexts import *
from .DenotTransformers import *
from .Flags import *
from .NameKinds import *
from .util.Spans import *
from .util.chaining import *
from .StdNames import *
from .NameOps import *
from .typer import Nullables

open class MixinOps(cls: ClassSymbol, thisPhase: DenotTransformer)(using Context):
    from .ast.tpd import *
    open val superCls: Symbol = cls.superClass
    open val mixins: List[ClassSymbol] = cls.mixins

    open lazy val JUnit4Annotations: List[Symbol] =
        List("Test", "Ignore", "Before", "After", "BeforeClass", "AfterClass").map(n => getClassIfDefined("org.junit." + n)).filter:
            _.exists

    open def mkForwarderSym(member: TermSymbol, extraFlags: FlagSet = EmptyFlags): TermSymbol =
        member.copy(owner = cls, name = member.name.stripScala2LocalSuffix, flags = member.flags &~ Deferred &~ Module | Synthetic | extraFlags, info = cls.thisType.memberInfo(member)).enteredAfter(thisPhase).asTerm.tap: forwarder =>
            forwarder.addAnnotations(member.annotations.filter(_.symbol != defn.TailrecAnnot))
            paramSymss = forwarder.paramSymss  # compute once; different from rawParamss
            forwarder.setParamss(paramSymss)
            atPhaseBeforeTransforms:
                for (src, dst) in member.paramSymss.flatten.filter(not _.isType).zip(paramSymss.flatten):
                    dst.addAnnotations(src.annotations)

    open def superRef(target: Symbol, span: Span = cls.span): Tree =
        sup =
            if (target.isConstructor and not target.owner.`is`(Trait)): Super(This(cls), tpnme.EMPTY)
            else: Super(This(cls), target.owner.name.asTypeName, target.owner)

        #println(i"super ref $target on $sup")
        ast.untpd.Select(sup.withSpan(span), target.name).withType(NamedType(sup.tpe, target))
        #sup.select(target)

    open def isInImplementingClass(sym: Symbol): Boolean =
        """ Is `sym` a member of implementing class `cls`?
            The test is performed at phase `thisPhase`.
        """
        atPhase(thisPhase)(cls.info.nonPrivateMember(sym.name).hasAltWith(_.symbol == sym))

    open def needsMixinForwarder(mixin: ClassSymbol, meth: Symbol): Boolean =
        """`meth` needs a forwarder in class `cls` if
           - A non-trait base class defines matching method. Example:
             class C {def f: Int}; trait T extends C {def f = 1}; class D extends T
             Even if C.f is abstract, the forwarder in D is needed, otherwise the JVM would
             resolve `D.f` to `C.f`, see jvms-6.5.invokevirtual.

           - There exists another concrete, matching method in any of the base classes, and
             the `mixinClass` does not itself extend that base class. In this case the
             forwarder is needed to disambiguate. Example:
               trait T1 {def f = 1}; trait T2 extends T1 {override def f = 2}; class C extends T2
             In C we don't need a forwarder for f because T2 extends T1, so the JVM resolves
             C.f to T2.f non-ambiguously. See jvms-5.4.3.3, "maximally-specific method".
               trait U1 {def f = 1}; trait U2 {self:U1 => override def f = 2}; class D extends U2
             In D the forwarder is needed, the interfaces U1 and U2 are unrelated at the JVM level.
        """
        lazy val competingMethods =
            cls.baseClasses.iterator.filter(_ `ne` meth.owner).map(base => meth.overriddenSymbol(base, cls)).filter:
                _.exists

        lazy val mixinSuperTraits = mixin.baseClasses.filter(_.`is`(Trait))

        lazy val needsForwarder =
            competingMethods.exists: m =>
                not m.owner.`is`(Trait) or (not m.`is`(Deferred) and not mixinSuperTraits.contains(m.owner))

        # JUnit 4 won't recognize annotated default methods, so always generate a forwarder for them.
        def generateJUnitForwarder: Boolean =
            meth.annotations.nonEmpty and JUnit4Annotations.exists(meth.hasAnnotation)
            and ctx.settings.mixinForwarderChoices.isAtLeastJunit

        # Similarly, Java serialization won't take into account a readResolve/writeReplace default method.
        def generateSerializationForwarder: Boolean =
            (meth.name == nme.readResolve or meth.name == nme.writeReplace)
            and meth.info.paramNamess.flatten.isEmpty

        not meth.isConstructor and meth.`is`(Method, butNot = PrivateOrAccessorOrDeferred) and (not meth.`is`(JavaDefined) or not meth.owner.`is`(Sealed) or meth.owner.children.contains(cls)) and (ctx.settings.mixinForwarderChoices.isTruthy or meth.owner.`is`(Scala2x) or needsForwarder or generateJUnitForwarder or generateSerializationForwarder) and isInImplementingClass(meth)
        and not meth.name.`is`(InlineAccessorName)
    end needsMixinForwarder

    private val PrivateOrAccessor: FlagSet = Private | Accessor
    private val PrivateOrAccessorOrDeferred: FlagSet = Private | Accessor | Deferred

    open def forwarderRhsFn(target: Symbol): List[List[Tree]] => Tree =
        prefss =>
            val (targs, vargss) = splitArgs(prefss)
            tapp = superRef(target).appliedToTypeTrees(targs)

            rhs =
                match vargss:
                case Nil | List(Nil):
                    # Overriding is somewhat loose about `()T` vs `=> T`, so just pick
                    # whichever makes sense for `target`
                    tapp.ensureApplied
                case _: tapp.appliedToArgss(vargss)

            if ctx.explicitNulls and target.`is`(JavaDefined) and not ctx.phase.erasedTypes:
                # We may forward to a super Java member in resolveSuper phase.
                # Since this is still before erasure, the type can be nullable
                # and causes error during checking. So we need to enable
                # unsafe-nulls to construct the rhs.
                Block(Nullables.importUnsafeNulls :: Nil, rhs)
            else: rhs
