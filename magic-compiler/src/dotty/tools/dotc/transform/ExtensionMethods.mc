#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
 * @author Martin Odersky
]#
# package dotty.tools.dotc
# package transform
from .dotty.tools.dotc.transform.MegaPhase import *
from .ValueClasses import *
from .dotty.tools.dotc.ast import tpd
from scala.collection import mutable
from .core import *
from .Types import *
from .Contexts import *
from .Names import *
from .Flags import *
from .DenotTransformers import *
from .Phases import *
from .SymDenotations import *
from .Symbols import *
from .StdNames import *
from .Denotations import *
from .TypeErasure import valueErasure, ErasedValueType
from .NameKinds import ExtMethName, BodyRetainerName
from .Decorators import *

open class ExtensionMethods extends MiniPhase, DenotTransformer, FullParameterization:
    """Perform Step 1 in the inline classes SIP: Creates extension methods for all
       methods in a value class, except parameter or super accessors, or constructors.

       Additionally, for a value class V, let U be the underlying type after erasure. We add
       to the companion module of V two cast methods:
        ```
         def u2evt$(x0: U): ErasedValueType(V, U)
         def evt2u$(x0: ErasedValueType(V, U)): U
        ```
       The casts are used in [[Erasure]] to make it typecheck, they are then removed
       in [[ElimErasedValueType]].
       This is different from the implementation of value classes in Scala 2
       (see SIP-15) which uses `asInstanceOf` which does not typecheck.

       Finally, if the constructor of a value class is private pr protected
       it is widened to public.

       Also, drop the Local flag from all private[this] and protected[this] members
       that will be moved to the companion object.
    """
    private val thisPhase: {self} = self
    from .tpd import cpy as _, *
    from .ExtensionMethods import *
    override open def phaseName: String = ExtensionMethods.name
    override open def description: String = ExtensionMethods.description
    override open def runsAfter: Set[String] = Set(ElimRepeated.name, ProtectedAccessors.name)  # protected accessors cannot handle code that is moved from class to companion object
    override open def runsAfterGroupsOf: Set[String] = Set(FirstTransform.name)  # need companion objects to exist
    override open def changesMembers: Boolean = True  # the phase adds extension methods

    override open def transform(ref: SingleDenotation)(using Context): SingleDenotation =
        match ref:
        case (moduleClassSym: ClassDenotation) if moduleClassSym.`is`(ModuleClass):
            match moduleClassSym.linkedClass:
            case (valueClass: ClassSymbol) if isDerivedValueClass(valueClass):
                cinfo = moduleClassSym.classInfo
                decls1 = cinfo.decls.cloneScope
                moduleSym = moduleClassSym.symbol.asClass

                def enterInModuleClass(sym: Symbol): Unit =
                    decls1.enter(sym)
                    # This is tricky: in this denotation transformer, we transform
                    # companion modules of value classes by adding methods to them.
                    # Running the transformer will create these methods, but they're
                    # only valid once it has finished running. This means we cannot use
                    # `ctx.withPhase(thisPhase.next)` here without potentially running
                    # into cycles. Instead, we manually set their validity after having
                    # created them to match the validity of the owner transformed
                    # denotation.
                    sym.validFor := thisPhase.validFor

                # Create extension methods
                for decl in valueClass.classInfo.decls:
                    if isMethodWithExtension(decl):
                        enterInModuleClass(createExtensionMethod(decl, moduleClassSym.symbol))
                # Create synthetic methods to cast values between the underlying type
                # and the ErasedValueType. These methods are removed in ElimErasedValueType.
                underlying = valueErasure(underlyingOfValueClass(valueClass))
                evt = ErasedValueType(valueClass.typeRef, underlying)

                u2evtSym =
                    newSymbol(
                        moduleSym,
                        nme.U2EVT,
                        Synthetic | Method,
                        MethodType(List(nme.x_0), List(underlying), evt)
                    )

                evt2uSym =
                    newSymbol(
                        moduleSym,
                        nme.EVT2U,
                        Synthetic | Method,
                        MethodType(List(nme.x_0), List(evt), underlying)
                    )

                enterInModuleClass(u2evtSym)
                enterInModuleClass(evt2uSym)
                moduleClassSym.copySymDenotation(info = cinfo.derivedClassInfo(decls = decls1))
            case _: moduleClassSym
        case (ref: SymDenotation):
            var ref1 := ref
            if (isMethodWithExtension(ref.symbol) and ref.hasAnnotation(defn.TailrecAnnot)):
                ref1 := ref.copySymDenotation()
                ref1.removeAnnotation(defn.TailrecAnnot)
            else if (ref.isConstructor and isDerivedValueClass(ref.owner) and ref.isOneOf(AccessFlags)):
                ref1 := ref.copySymDenotation()
                ref1.resetFlag(AccessFlags)
            # Drop the Local flag from all private[this] and protected[this] members
            # that will be moved to the companion object.
            if (ref.`is`(Local) and isDerivedValueClass(ref.owner)):
                if (ref1 `ne` ref): ref1.resetFlag(Local)
                else: ref1 := ref1.copySymDenotation(initFlags = ref1.flags &~ Local)
            ref1
        case _:
            match ref.info:
            case ClassInfo(pre, cls, _, _, _) if cls.`is`(ModuleClass):
                match cls.linkedClass:
                case (valueClass: ClassSymbol) if isDerivedValueClass(valueClass):
                    info1 = atPhase(ctx.phase.next)(cls.denot).asClass.classInfo.derivedClassInfo(prefix = pre)
                    ref.derivedSingleDenotation(ref.symbol, info1)
                case _: ref
            case _: ref

    #[protected]# open def rewiredTarget(target: Symbol, derived: Symbol)(using Context): Symbol =
        if (isMethodWithExtension(target) and target.owner.linkedClass == derived.owner):
            extensionMethod(target)
        else: NoSymbol

    private def createExtensionMethod(imeth: Symbol, staticClass: Symbol)(using Context): TermSymbol =
        extensionMeth =
            newSymbol(
                staticClass,
                extensionName(imeth),
                (imeth.flags | Final) &~ (Override | Protected | AbsOverride),
                fullyParameterizedType(imeth.info, imeth.owner.asClass),
                privateWithin = imeth.privateWithin,
                coord = imeth.coord
            )

        atPhase(thisPhase)(extensionMeth.addAnnotations(imeth.annotations))
        # need to change phase to add tailrec annotation which gets removed from original method in the same phase.
        extensionMeth

    private val extensionDefs = MutableSymbolMap[mutable.ListBuffer[Tree]]()

    # todo: check that when transformation finished map is empty

    override open def transformTemplate(tree: tpd.Template)(using Context): tpd.Tree =
        if isDerivedValueClass(ctx.owner):
            #[ This is currently redundant since value classes may not
               wrap over other value classes anyway.
              checkNonCyclic(ctx.owner.pos, Set(), ctx.owner) ]#
            tree
        else if ctx.owner.isStaticOwner:
            match extensionDefs.remove(tree.symbol.owner):
            case (defns: mutable.ListBuffer[Tree]) if defns.nonEmpty:
                cpy.Template(tree)(body = tree.body ++ defns.map(transformFollowing(_)))
            case _: tree
        else: tree

    override open def transformDefDef(tree: tpd.DefDef)(using Context): tpd.Tree =
        if (isMethodWithExtension(tree.symbol)):
            origMeth = tree.symbol
            origClass = ctx.owner.asClass
            staticClass = origClass.linkedClass
            assert(
                staticClass.exists,
                s"{origClass} lacks companion, {origClass.owner.definedPeriodsString} {origClass.owner.info.decls} {origClass.owner.info.decls}"
            )
            extensionMeth = extensionMethod(origMeth)
            report.log:
                s"Value class {origClass} spawns extension method.\n  Old: {origMeth.showDcl}\n  New: {extensionMeth.showDcl}"
            store = extensionDefs.getOrElseUpdate(staticClass, new mutable.ListBuffer[Tree])
            store += fullyParameterizedDef(extensionMeth, tree)
            cpy.DefDef(tree)(rhs = forwarder(extensionMeth, tree))
        else: tree

object ExtensionMethods:
    val name: String = "extmethods"
    val description: String = "expand methods of value classes with extension methods"

    def extensionName(imeth: Symbol)(using Context): TermName =
        """ Name of the extension method that corresponds to given instance method `meth`."""
        ExtMethName:
            match imeth.name.asTermName:
            case BodyRetainerName(name): name
            case name: name

    def extensionMethod(imeth: Symbol)(using Context): TermSymbol =
        """ Return the extension method that corresponds to given instance method `meth`."""
        atPhase(extensionMethodsPhase.next):
            # FIXME use toStatic instead?
            companion = imeth.owner.companionModule
            companionInfo = companion.info
            candidates = companionInfo.decl(extensionName(imeth)).alternatives

            # See the documentation of `memberSignature` to understand why `.stripPoly.ensureMethodic` is needed here.
            def matches(candidate: SingleDenotation) =
                FullParameterization.memberSignature(candidate.info) == imeth.info.stripPoly.ensureMethodic.signature and:
                    if imeth.targetName == imeth.name:
                        # imeth does not have a @targetName annotation, candidate should not have one either
                        candidate.symbol.targetName == candidate.symbol.name
                    else:
                        # imeth has a @targetName annotation, candidate's target name must match
                        imeth.targetName == candidate.symbol.targetName

            matching = candidates.filter(matches)
            assert(
                matching.nonEmpty,
                i"no extension method found for:\n          |\n          |  {imeth}:{imeth.info.show} with signature {imeth.info.signature} in {companion.moduleClass}\n          |\n          | Candidates:\n          |\n          | {candidates.map(c => s"{c.name}:{c.info.show}").mkString("\n")}\n          |\n          | Candidates (signatures normalized):\n          |\n          | {candidates.map(c => s"{c.name}:{c.info.signature}:{FullParameterization.memberSignature(c.info)}").mkString("\n")}"
            )
            if matching.tail.nonEmpty:
                # this case will report a "have the same erasure" error later at erasure phase
                report.log(i"multiple extension methods match {imeth}: {candidates.map(c => i"{c.name}:{c.info}")}")
            matching.head.symbol.asTerm
