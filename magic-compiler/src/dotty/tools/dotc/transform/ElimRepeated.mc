# package dotty.tools
# package dotc
# package transform
from .core import *
from .StdNames import nme
from .Types import *
from .transform.MegaPhase import *
from .Flags import *
from .Contexts import *
from .Symbols import *
from .Decorators import *
from .Denotations import *
from .SymDenotations import *
from .DenotTransformers import *
from .NullOpsDecorator import *
from .util.Spans import Span

object ElimRepeated:
    val name: String = "elimRepeated"
    val description: String = "rewrite vararg parameters and arguments"

open class ElimRepeated extends MiniPhase, InfoTransformer:
    """ A transformer that eliminates repeated parameters (T*) from all types, replacing
        them with Seq or Array types and adapting repeated arguments to conform to
        the transformed type if needed.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = ElimRepeated.name
    override open def description: String = ElimRepeated.description
    override open def changesMembers: Boolean = True  # the phase adds vararg forwarders

    open def transformInfo(tp: Type, sym: Symbol)(using Context): Type =
        elimRepeated(tp, sym.`is`(JavaDefined))

    override open def transform(ref: SingleDenotation)(using Context): SingleDenotation =
        """ Create forwarder symbols for the methods that are annotated
            with `@varargs` or that override java varargs.

            The definitions (DefDef) for these symbols are created by transformDefDef.
        """
        def transformVarArgs(sym: Symbol, isJavaVarargsOverride: Boolean): Unit =
            hasAnnotation = hasVarargsAnnotation(sym)
            hasRepeatedParam = hasRepeatedParams(sym)
            if hasRepeatedParam:
                parentHasAnnotation = parentHasVarargsAnnotation(sym)
                if isJavaVarargsOverride or hasAnnotation or parentHasAnnotation:
                    # java varargs are more restrictive than scala's
                    # see https://github.com/scala/bug/issues/11714
                    validJava = isValidJavaVarArgs(sym.info)
                    if not validJava:
                        report.error(
                            em"To generate java-compatible varargs:\n                      |  - there must be a single repeated parameter\n                      |  - it must be the last argument in the last parameter list\n                      |",
                            sym.sourcePos
                        )
                    else: addVarArgsForwarder(sym, isJavaVarargsOverride, hasAnnotation, parentHasAnnotation)
            else if hasAnnotation:
                report.error(
                    "A method without repeated parameters cannot be annotated with @varargs",
                    sym.sourcePos
                )

        end
        match super.transform(ref):
        case (ref1: SymDenotation) if ref1.`is`(Method, butNot = JavaDefined):
            sym = ref1.symbol
            isJavaVarargsOverride = (ref1 `ne` ref) and overridesJava(sym)
            transformVarArgs(sym, isJavaVarargsOverride)
            if isJavaVarargsOverride:
                # This method won't override the corresponding Java method at the end of this phase,
                # only the forwarder added by `addVarArgsForwarder` will.
                ref1.copySymDenotation(initFlags = ref1.flags &~ Override)
            else: ref1
        case ref1: ref1

    override open def infoMayChange(sym: Symbol)(using Context): Boolean = sym.`is`(Method)

    private def overridesJava(sym: Symbol)(using Context) =
        """ Does `sym` override a symbol defined in a Java class? One might think that
            this can be expressed as

                sym.allOverriddenSymbols.exists(_.is(JavaDefined))

            but that does not work, since `allOverriddenSymbols` gets confused because the
            signatures of a Java varargs method and a Scala varargs override are not the same.
        """
        sym.memberCanMatchInheritedSymbols and sym.owner.info.baseClasses.drop(1).exists: bc =>
            bc.`is`(JavaDefined) and:
                other = bc.info.nonPrivateDecl(sym.name)
                other.hasAltWith(alt => sym.owner.thisType.memberInfo(alt.symbol).matchesLoosely(sym.info))

    private def hasVarargsAnnotation(sym: Symbol)(using Context) = sym.hasAnnotation(defn.VarargsAnnot)

    private def parentHasVarargsAnnotation(sym: Symbol)(using Context) =
        sym.allOverriddenSymbols.exists(hasVarargsAnnotation)

    private def isVarargsMethod(sym: Symbol)(using Context) =
        hasVarargsAnnotation(sym)
        or hasRepeatedParams(sym) and (overridesJava(sym) or sym.allOverriddenSymbols.exists(hasVarargsAnnotation))

    private def elimRepeated(tp: Type, isJava: Boolean)(using Context): Type =
        """ Eliminate repeated parameters from method types."""
        match tp.stripTypeVar:
        case MethodTpe(paramNames, paramTypes, resultType) as tp:
            resultType1 = elimRepeated(resultType, isJava)

            paramTypes1 =
                lastIdx = paramTypes.length - 1
                if lastIdx >= 0:
                    last = paramTypes(lastIdx)
                    if last.isRepeatedParam: paramTypes.updated(lastIdx, last.translateFromRepeated(toArray = isJava))
                    else: paramTypes
                else: paramTypes

            tp.derivedLambdaType(paramNames, paramTypes1, resultType1)
        case (tp: PolyType):
            tp.derivedLambdaType(tp.paramNames, tp.paramInfos, elimRepeated(tp.resultType, isJava))
        case tp: tp

    override open def transformApply(tree: Apply)(using Context): Tree =
        args =
            tree.args.mapConserve: arg =>
                if isSpread(arg):
                    expr =
                        match arg:
                        case (t: Typed): t.expr
                        case _: arg  # if the argument has been lifted it's not a Typed (often it's an Ident)

                    isJavaDefined = tree.fun.symbol.`is`(JavaDefined)
                    if isJavaDefined: adaptToArray(expr)
                    else if expr.tpe.derivesFrom(defn.ArrayClass): arrayToSeq(expr)
                    else: expr
                else: arg

        cpy.Apply(tree)(tree.fun, args)

    private def adaptToArray(tree: Tree)(using ctx: Context): Tree =
        match tree:
        case SeqLiteral(elems, elemtpt): JavaSeqLiteral(elems, elemtpt).withSpan(tree.span)
        case _:
            elemTp = tree.tpe.elemType

            adapted =
                if tree.tpe.derivesFrom(defn.ArrayClass): tree
                else:
                    ref(defn.DottyArraysModule).select(nme.seqToArray).appliedToType(elemTp).appliedTo(
                        tree,
                        clsOf(elemTp)
                    )

            # This seemingly redundant type ascription is needed because the result
            # type of `adapted` might be erased to `Object`, but we need to keep
            # the precise result type at erasure for `Erasure.Boxing.cast` to adapt
            # a primitive array into a reference array if needed.
            # Test case in tests/run/t1360.scala.
            Typed(adapted, TypeTree(defn.ArrayOf(elemTp)))

    private def arrayToSeq(tree: Tree)(using Context): Tree =
        """ Convert an Array into a scala.Seq"""
        wrapArray(tree, tree.tpe.elemType)

    override open def transformDefDef(tree: DefDef)(using Context): Tree =
        """ Generate the method definitions for the varargs forwarders created in transform"""
        # If transform reported an error, don't go further
        if ctx.reporter.hasErrors: return tree
        sym = tree.symbol
        isVarArgs = atPhase(thisPhase)(isVarargsMethod(sym))
        if isVarArgs:
            # Get the symbol generated in transform
            forwarderType = atPhase(thisPhase)(toJavaVarArgs(sym.info))

            forwarderSym =
                currentClass.info.decl(sym.name).alternatives.find(_.info.matches(forwarderType)).get.symbol.asTerm

            # Generate the method
            forwarderDef =
                DefDef(forwarderSym, prefss =>
                    val init :+ (last :+ vararg) = (prefss: @unchecked)
                    # Can't call `.argTypes` here because the underlying array type is of the
                    # form `Array[? <: SomeType]`, so we need `.argInfos` to get the `TypeBounds`.
                    elemtp = vararg.tpe.widen.argInfos.head
                    ref(sym.termRef).appliedToArgss(init).appliedToTermArgs(last :+ wrapArray(vararg, elemtp)).withSpan:
                        Span(tree.span.start)
                ).withSpan(tree.span.toSynthetic)

            Thicket(tree, forwarderDef)
        else: tree

    private def hasRepeatedParams(sym: Symbol)(using Context): Boolean =
        """ Is there a repeated parameter in some parameter list?"""
        sym.info.paramInfoss.nestedExists(_.isRepeatedParam)

    private def isValidJavaVarArgs(tp: Type)(using Context): Boolean =
        """ Is this the type of a method that has a repeated parameter type as
            its last parameter in the last parameter list?
        """
        match tp:
        case (mt: MethodType):
            val initp :+ lastp = (mt.paramInfoss: @unchecked)
            initp.forall(_.forall(not _.isRepeatedParam)) and lastp.nonEmpty and lastp.init.forall(not _.isRepeatedParam)
            and lastp.last.isRepeatedParam
        case (pt: PolyType): isValidJavaVarArgs(pt.resultType)
        case _:
            raise:
                new Exception("Match error in @varargs checks. This should not happen, please open an issue " + tp)

    private def addVarArgsForwarder(original: Symbol, isBridge: Boolean, hasAnnotation: Boolean, parentHasAnnotation: Boolean)(using Context): Unit =
        """ Add the symbol of a Java varargs forwarder to the scope.
            It retains the flags of the original method except `Deferred`,
            since the forwarder's body is synthesized in `transformDefDef`.

            @param original the original method symbol
            @param isBridge true if we are generating a "bridge" (synthetic override forwarder)
            @param hasAnnotation true if the method is annotated with `@varargs`
            @param parentHasAnnotation true if the method overrides a method that is annotated with `@varargs`

            A forwarder is necessary because the following holds:
              - the varargs in `original` will change from `RepeatedParam[T]` to `Seq[T]` after this phase
              - _but_ the callers of the method expect its varargs to be changed to `Array[? <: T]`
            The solution is to add a method that converts its argument from `Array[? <: T]` to `Seq[T]` and
            forwards it to the original method.
        """
        owner = original.owner
        if not owner.isClass:
            report.error("inner methods cannot be annotated with @varargs", original.sourcePos)
            return
        classInfo = owner.info
        # For simplicity we always set the varargs flag,
        # although it's not strictly necessary for overrides.
        flags = (original.flags &~ Deferred) | JavaVarargs

        # The java-compatible forwarder symbol
        forwarder =
            original.copy(
                flags =
                    if isBridge: flags | Artifact
                    else if hasAnnotation and not parentHasAnnotation: flags &~ Override
                    else: flags
                , info = toJavaVarArgs(original.info)
            ).asTerm

        # Find methods that would conflict with the forwarder if the latter existed.
        # This needs to be done at thisPhase so that parent @varargs don't conflict.
        conflicts =
            classInfo.member(original.name).altsWith: s =>
                s.matches(forwarder) and not (isBridge and s.`is`(JavaDefined))

        match conflicts:
        case conflict :: _:
            src =
                if hasAnnotation: "@varargs"
                else if isBridge: "overriding a java varargs method"
                else: "@varargs (on overridden method)"

            report.error(
                s"{src} produces a forwarder method that conflicts with {conflict.showDcl}",
                original.srcPos
            )
        case Nil: forwarder.enteredAfter(thisPhase)
    end addVarArgsForwarder

    private def toJavaVarArgs(tp: Type)(using Context): Type =
        """ Convert type from Scala to Java varargs method"""
        match tp:
        case (tp: PolyType):
            tp.derivedLambdaType(tp.paramNames, tp.paramInfos, toJavaVarArgs(tp.resultType))
        case (tp: MethodType):
            match tp.resultType:
            case (m: MethodType): #[ multiple param lists ]# tp.derivedLambdaType(tp.paramNames, tp.paramInfos, toJavaVarArgs(m))
            case _:
                val init :+ last = (tp.paramInfos: @unchecked)
                vararg = varargArrayType(last)
                tp.derivedLambdaType(tp.paramNames, init :+ vararg, tp.resultType)

    private def varargArrayType(tp: Type)(using Context): Type =
        """ Translate a repeated type T* to an `Array[? <: Upper]`
            such that it is compatible with java varargs.

            When necessary we set `Upper = T & AnyRef`
            to prevent the erasure of `Array[? <: Upper]` to Object,
            which would break the varargs from Java.
        """
        array = tp.translateFromRepeated(toArray = True)  # Array[? <: T]
        element = array.elemType.hiBound  # T
        if element <:< defn.AnyRefType or ctx.mode.`is`(Mode.SafeNulls) and element.stripNull() <:< defn.AnyRefType or element.typeSymbol.isPrimitiveValueClass:
            array
        else: defn.ArrayOf(TypeBounds.upper(AndType(element, defn.AnyRefType)))
        # Array[? <: T & AnyRef]
