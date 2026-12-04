# package dotty.tools
# package dotc
# package typer
from .core import *
from .core.TypeErrors import TypeError
from .ast import Trees, tpd, untpd, TreeTypeMap
from .ast.Desugar import desugar
from .util.Stats import record
from .util import SrcPos, NoSourcePosition
from .Contexts import *
from .Flags import *
from .Symbols import *
from .Denotations import Denotation
from .Types import *
from .Decorators import *
from .ErrorReporting import *
from .Trees import *
from .Names import *
from .StdNames import *
from .ContextOps import *
from .NameKinds import DefaultGetterName
from .Typer import tryEither
from .ProtoTypes import *
from .Inferencing import *
from .reporting import *
from .reporting.messages import DefaultShadowsGiven, ExtractorNotFound, MissingArgument, MissingImplicitParameterInEmptyArguments, NotAnExtractor, NotFoundMsg, OnlyFullyDependentAppliedConstructorType, PointlessAppliedConstructorType, TypeMismatch, UnapplyInvalidNumberOfArguments, UnapplyInvalidReturnType, UnexpectedPatternForSummonFrom
from .Nullables import *
from .NullOpsDecorator import *
from .config import Feature, MigrationVersion, SourceVersion
from .util import Property
from .util.chaining import tap
from .collection import mutable
from .config.Printers import overload, typr, unapp
from .inlines import Inlines
from .TypeApplications import *
from .Annotations import Annotation
from .Constants import Constant, IntTag
from .Denotations import SingleDenotation
from .annotation import threadUnsafe
from .cc.CaptureOps import adaptCapSet
from scala.annotation import tailrec

object Applications:
    from .tpd import *

    val HasSpreads = new Property.StickyKey[Unit]
    """ Attachment key for SeqLiterals containing spreads. Eliminated at PostTyper"""

    object spread:
        """ An extractor for spreads in sequence literals"""
        def apply(arg: Tree, elemtpt: Tree)(using Context) =
            ref(defn.spreadMethod).appliedToTypeTree(elemtpt).appliedTo(arg)

        def unapply(arg: Apply)(using Context): Option[Tree] =
            match arg:
            case Apply(fn, x :: Nil) if fn.symbol == defn.spreadMethod: Some(x)
            case _: `None`

    def extractorMember(tp: Type, name: Name)(using Context): SingleDenotation =
        tp.member(name).suchThat(sym => sym.info.isParameterless and sym.info.widenExpr.isValueType)

    def extractorMemberType(tp: Type, name: Name, errorPos: SrcPos)(using Context): Type =
        ref = extractorMember(tp, name)
        if (ref.isOverloaded):
            errorType(em"Overloaded reference to {ref} is not allowed in extractor", errorPos)
        ref.info.widenExpr.annotatedToRepeated

    def isProductMatch(tp: Type, numArgs: Int, errorPos: SrcPos = NoSourcePosition)(using Context): Boolean =
        """ Does `tp` fit the "product match" conditions as an unapply result type
            for a pattern with `numArgs` subpatterns?
            This is the case if `tp` has members `_1` to `_N` where `N == numArgs`.
        """
        numArgs > 0 and productArity(tp, errorPos) == numArgs

    def isProductSeqMatch(tp: Type, numArgs: Int, errorPos: SrcPos = NoSourcePosition)(using Context): Boolean =
        """ Does `tp` fit the "product-seq match" conditions as an unapply result type
            for a pattern with `numArgs` subpatterns?
            This is the case if (1) `tp` has members `_1` to `_N` where `N <= numArgs + 1`.
                                (2) `tp._N` conforms to Seq match
        """
        arity = productArity(tp, errorPos)
        arity > 0 and arity <= numArgs + 1
        and unapplySeqTypeElemTp(productSelectorTypes(tp, errorPos).last).exists

    def isNonEmptyTupleSeqMatch(tp: Type, numArgs: Int, errorPos: SrcPos = NoSourcePosition)(using Context): Boolean =
        """ Does `tp` fit the "product-seq match" conditions for a `NonEmptyTuple` as
            an unapply result type for a pattern with `numArgs` subpatterns?
            This is the case if (1) `tp` derives from `NonEmptyTuple`.
                                (2) `tp.tupleElementTypes` exists.
                                (3) `tp.tupleElementTypes.last` conforms to Seq match
        """
        tp.derivesFrom(defn.NonEmptyTupleClass) and tp.tupleElementTypes.exists: elemTypes =>
            arity = elemTypes.size
            arity > 0 and arity <= numArgs + 1 and unapplySeqTypeElemTp(elemTypes.last).exists

    def isGetMatch(tp: Type, errorPos: SrcPos = NoSourcePosition)(using Context): Boolean =
        """ Does `tp` fit the "get match" conditions as an unapply result type?
            This is the case of `tp` has a `get` member as well as a
            parameterless `isEmpty` member of result type `Boolean`.
        """
        extractorMemberType(tp, nme.isEmpty, errorPos).widenSingleton.isRef(defn.BooleanClass)
        and extractorMemberType(tp, nme.get, errorPos).exists

    def unapplySeqTypeElemTp(getTp: Type)(using Context): Type =
        """ If `getType` is of the form:
            ```
            {
              def lengthCompare(len: Int): Int // or, def length: Int
              def apply(i: Int): T = a(i)
              def drop(n: Int): scala.collection.Seq[T]
              def toSeq: scala.collection.Seq[T]
            }
            ```
            returns `T`, otherwise NoType.
        """
        def lengthTp = ExprType(defn.IntType)
        def lengthCompareTp = MethodType(List(defn.IntType), defn.IntType)
        def applyTp(elemTp: Type) = MethodType(List(defn.IntType), elemTp)
        def dropTp(elemTp: Type) = MethodType(List(defn.IntType), defn.CollectionSeqType.appliedTo(elemTp))
        def toSeqTp(elemTp: Type) = ExprType(defn.CollectionSeqType.appliedTo(elemTp))
        # the result type of `def apply(i: Int): T`
        elemTp = getTp.member(nme.apply).suchThat(_.info <:< applyTp(WildcardType)).info.resultType
        def hasMethod(name: Name, tp: Type) = getTp.member(name).suchThat(getTp.memberInfo(_) <:< tp).exists

        isValid =
            elemTp.exists and (hasMethod(nme.lengthCompare, lengthCompareTp) or hasMethod(nme.length, lengthTp)) and hasMethod(nme.drop, dropTp(elemTp))
            and hasMethod(nme.toSeq, toSeqTp(elemTp))

        if (isValid): elemTp else: NoType

    def namedTupleOrProductTypes(tp: Type)(using Context): List[Type] =
        if tp.isNamedTupleType: tp.namedTupleElementTypes(True).map(_(1))
        else: productSelectorTypes(tp, NoSourcePosition)

    def productSelectorTypes(tp: Type, errorPos: SrcPos)(using Context): List[Type] =
        if tp.isError: Nil
        else:
            sels = [extractorMemberType(tp, nme.selectorName(n), errorPos) for n in Iterator.`from`(0)]
            sels.takeWhile(_.exists).toList

    def tupleComponentTypes(tp: Type)(using Context): List[Type] =
        match tp.widenExpr.dealias.normalized:
        case defn.NamedTuple(_, vals): tupleComponentTypes(vals)
        case (tp: AppliedType):
            if defn.isTupleClass(tp.tycon.typeSymbol): tp.args
            else if tp.tycon.derivesFrom(defn.PairClass):
                val List(head, tail) = tp.args
                head :: tupleComponentTypes(tail)
            else: Nil
        case _: Nil

    def productArity(tp: Type, errorPos: SrcPos = NoSourcePosition)(using Context): Int =
        if (defn.isProductSubType(tp)): productSelectorTypes(tp, errorPos).size else: -1

    def productSelectors(tp: Type)(using Context): List[Symbol] =
        sels =
            [tp.member(nme.selectorName(n)).suchThat(_.info.isParameterless).symbol for n in Iterator.`from`(0)]

        sels.takeWhile(_.exists).toList

    def productSeqSelectors(tp: Type, argsNum: Int, pos: SrcPos)(using Context): List[Type] =
        seqSelectors(productSelectorTypes(tp, pos), argsNum)

    def nonEmptyTupleSeqSelectors(tp: Type, argsNum: Int, pos: SrcPos)(using Context): List[Type] =
        seqSelectors(tp.tupleElementTypes.get, argsNum)

    private def seqSelectors(selectorTypes: List[Type], argsNum: Int)(using Context): List[Type] =
        arity = selectorTypes.length
        elemTp = unapplySeqTypeElemTp(selectorTypes.last)
        (0 `until` argsNum).map(i => if (i < arity - 1): selectorTypes(i) else: elemTp).toList
    end seqSelectors

    def javaRecordFields(tp: Type)(using Context): (Boolean, List[Name]) =
        """ The component names of the Java record type `tp`, and whether its last
            component is a repeated (vararg) parameter, from its
            `@JavaRecordFields` annotation. The annotation is attached by
            `JavaParsers.recordDecl` (from the record header) and by the
            `ClassfileParser` (from the `Record` classfile attribute); since
            annotations are pickled, it is also available on record symbols
            unpickled from TASTy in pipelined compilation.
        """
        match tp.classSymbol.getAnnotation(defn.JavaRecordFieldsAnnot):
        case Some(annot):
            match annot.tree:
            case JavaRecordFieldsAnnot(isVararg, names): (isVararg, names)
            case _: (False, Nil)
        case `None`: (False, Nil)

    open class UnapplyArgs(unapplyResult: Type, unapplyFn: Tree, unadaptedArgs: List[untpd.Tree], pos: SrcPos)(using Context):
        """ A utility class that matches results of unapplys with patterns. Two queryable members:
               val argTypes: List[Type]
               def typedPatterns(qual: untpd.Tree, typer: Typer): List[Tree]
            TODO: Move into Applications trait. No need to keep it outside. But it's a large
                  refactor, so do this when the rest is merged.
        """
        private var args := unadaptedArgs

        private def getName(fn: Tree): Name =
            match fn:
            case TypeApply(fn, _): getName(fn)
            case Apply(fn, _): getName(fn)
            case (fn: RefTree): fn.name

        private val unapplyName = getName(unapplyFn)  # tolerate structural `unapply`, which does not have a symbol
        private def getTp = extractorMemberType(unapplyResult, nme.get, pos)

        private def fail =
            report.error(UnapplyInvalidReturnType(unapplyResult, unapplyName), pos)
            Nil

        private def unapplySeq(tp: Type)(fallback: => List[Type]): List[Type] =
            elemTp = unapplySeqTypeElemTp(tp)
            if elemTp.exists: args.map(Function.const(elemTp))
            else if isProductSeqMatch(tp, args.length, pos): productSeqSelectors(tp, args.length, pos)
            else if isNonEmptyTupleSeqMatch(tp, args.length, pos):
                nonEmptyTupleSeqSelectors(tp, args.length, pos)
            else: fallback

        private def tryAdaptPatternArgs(elems: List[untpd.Tree], pt: Type)(using Context): Option[List[untpd.Tree]] =
            match namedTupleOrProductTypes(pt):
            case List(defn.NamedTuple(_, _)):
                # if the product types list is a singleton named tuple, autotupling might be applied, so don't fail eagerly
                tryEither[Option[List[untpd.Tree]]](Some(desugar.adaptPatternArgs(elems, pt, pos))): (_, _) =>
                    `None`
            case pts: Some(desugar.adaptPatternArgs(elems, pt, pos))

        private def getUnapplySelectors(tp: Type)(using Context): List[Type] =
            # We treat patterns as product elements if
            # they are named, or there is more than one pattern
            isProduct =
                match args:
                case x :: xs: x.isInstanceOf[untpd.NamedArg] or xs.nonEmpty
                case _: False

            if isProduct and not tp.derivesFrom(defn.SeqClass):
                productUnapplySelectors(tp).getOrElse:
                    # There are unapplys with return types which have `get` and `_1, ..., _n`
                    # as members, but which are not subtypes of Product. So `productUnapplySelectors`
                    # would return None for these, but they are still valid types
                    # for a get match. A test case is pos/extractors.scala.
                    sels = productSelectorTypes(tp, pos)
                    if (sels.length == args.length): sels else: tp :: Nil
            else: tp :: Nil

        private def productUnapplySelectors(tp: Type)(using Context): Option[List[Type]] =
            validatedTupleElements = desugar.checkWellFormedTupleElems(args)
            if defn.isProductSubType(tp) and args.lengthCompare(productArity(tp)) <= 0:
                match tryAdaptPatternArgs(validatedTupleElements, tp):
                case Some(args1) if isProductMatch(tp, args1.length, pos):
                    args := args1
                    Some(productSelectorTypes(tp, pos))
                case _: `None`
            else:
                match tp.widen.normalized.dealias:
                case defn.NamedTuple(_, tt) as tp:
                    match tryAdaptPatternArgs(validatedTupleElements, tp):
                    case Some(args1):
                        args := args1
                        tt.tupleElementTypes
                    case _: `None`
                case _: `None`

        open val argTypes: List[Type] =
            """ The computed argument types which will be the scrutinees of the sub-patterns."""
            if unapplyName == nme.unapplySeq:
                unapplySeq(unapplyResult)(if (isGetMatch(unapplyResult, pos)): unapplySeq(getTp)(fail) else: fail)
            else:
                assert(unapplyName == nme.unapply)
                # this will cause a "wrong number of arguments in pattern" error later on,
                # which is better than the message in `fail`.
                productUnapplySelectors(unapplyResult).getOrElse:
                    if isGetMatch(unapplyResult, pos): getUnapplySelectors(getTp)
                    else if unapplyResult.derivesFrom(defn.BooleanClass): Nil
                    else if unapplyResult.derivesFrom(defn.NonEmptyTupleClass):
                        unapplyResult.tupleElementTypes.getOrElse(Nil)
                    else if defn.isProductSubType(unapplyResult) and productArity(unapplyResult, pos) != 0:
                        productSelectorTypes(unapplyResult, pos)
                    else: fail

        open def typedPatterns(qual: untpd.Tree, typer: Typer): List[Tree] =
            """ The typed pattens of this unapply"""
            unapp.println(i"unapplyQual = {qual}, unapplyArgs = {unapplyResult} with {argTypes} / {args}")
            for argType in argTypes: assert(not isBounds(argType), unapplyResult.show)

            alignedArgs =
                match argTypes:
                case argType :: Nil if args.lengthCompare(1) > 0 and Feature.autoTuplingEnabled and defn.isTupleNType(argType.normalizedTupleType):
                    untpd.Tuple(args) :: Nil
                case _: args

            varArgs = alignedArgs.filter(untpd.isSpread)
            isProductSeqMatch = argTypes.length > 1 and argTypes.last.derivesFrom(defn.SeqClass)

            hasInvalidSeqWildcard =
                if varArgs.nonEmpty and unapplyName != nme.unapplySeq and not isProductSeqMatch:
                    report.error(
                        em"Sequence wildcard pattern is not allowed for {unapplyName}, only unapplySeq is allowed",
                        varArgs.head.srcPos
                    )
                    True
                else if varArgs.nonEmpty and unapplyName == nme.unapplySeq:
                    sym = unapplyFn.symbol
                    # if the extractor also defines unapply
                    if sym.exists and sym.owner.info.member(nme.unapply).exists:
                        report.error(
                            em"Sequence wildcard pattern is not allowed when the extractor also defines unapply, only unapplySeq is allowed",
                            varArgs.head.srcPos
                        )
                        True
                    else: False
                else: False

            alignedArgTypes =
                if argTypes.length == alignedArgs.length: argTypes
                else if hasInvalidSeqWildcard: alignedArgs.map(_ => WildcardType)
                else:
                    report.error(UnapplyInvalidNumberOfArguments(qual, argTypes), pos)
                    argTypes.take(args.length) ++ List.fill(argTypes.length - args.length)(WildcardType)

            if varArgs.length >= 2:
                report.error(em"Only one spread pattern allowed in sequence", varArgs(1).srcPos)
            alignedArgs.lazyZip(alignedArgTypes).map(typer.typed(_, _)).showing(
                i"unapply patterns = {result}",
                unapp
            )
    end UnapplyArgs

    def wrapDefs(defs: mutable.ListBuffer[Tree] | Null, tree: Tree)(using Context): Tree =
        if (defs != None and defs.nonEmpty): tpd.Block(defs.toList, tree) else: tree

    private def mappedAltInfo(sym: Symbol)(using Context): Option[(Type, Int)] =
        """ Optionally, if `sym` is a symbol created by `resolveMapped`, i.e. representing
            a mapped alternative, the original prefix of the alternative and the number of
            skipped term parameters.
        """
        sym.getAnnotation(defn.MappedAlternativeAnnot).traverse: ann =>
            yield:
                val AppliedType(_, pre :: ConstantType(c) :: Nil) = (ann.tree.tpe: @unchecked)
                (pre, c.intValue)

    def findDefaultGetter(fn: Tree, n: Int, testOnly: Boolean)(using Context): Tree =
        """ Find reference to default parameter getter for parameter #n in current
            parameter list, or EmptyTree if none was found.
            @param fn       the tree referring to the function part of this call
            @param n        the index of the parameter in the parameter list of the call
            @param testOnly true iff we just want to find out whether a getter exists
        """
        def reifyPrefix(pre: Type): Tree =
            match pre:
            case (pre: SingletonType): singleton(pre, needLoad = not testOnly)
            case pre if testOnly:
                # In this case it is safe to skolemize now; we will produce a stable prefix for the actual call.
                ref(pre.narrow())
            case _: EmptyTree

        if fn.symbol.hasDefaultParams:
            meth = fn.symbol.asTerm
            idx = n + numArgs(fn)
            match methPart(fn):
            case Select(receiver, _): findDefaultGetter(meth, receiver, idx)
            case mr:
                match mappedAltInfo(meth):
                case Some((pre, skipped)): findDefaultGetter(meth, reifyPrefix(pre), idx + skipped)
                case `None`: findDefaultGetter(meth, reifyPrefix(mr.tpe.normalizedPrefix), idx)
        else: EmptyTree
        # structural applies don't have symbols or defaults
    end findDefaultGetter

    def findDefaultGetter(meth: TermSymbol, receiver: Tree, idx: Int)(using Context): Tree =
        """ Find reference to default parameter getter for method `meth` numbered `idx`
            selected from given `receiver`, or EmptyTree if none was found.
            @param meth     the called method (can be mapped by resolveMapped)
            @param receiver the receiver of the original method call, which determines
                            where default getters are found
            @param idx      the index of the searched for default getter, as encoded in its name
        """
        getterPrefix = if (meth.`is`(Synthetic) and meth.name == nme.apply): nme.CONSTRUCTOR else: meth.name
        getterName = DefaultGetterName(getterPrefix, idx)
        if receiver.isEmpty:
            def findGetter(cx: Context): Tree =
                if cx `eq` NoContext: EmptyTree
                else if cx.scope != cx.outer.scope and cx.denotNamed(meth.name).hasAltWith(_.symbol == meth):
                    denot = cx.denotNamed(getterName)
                    if denot.exists: ref(TermRef(cx.owner.thisType, getterName, denot)) else: findGetter(cx.outer)
                else: findGetter(cx.outer)

            findGetter(ctx)
        else:
            def selectGetter(qual: Tree): Tree =
                getterDenot =
                    qual.tpe.member(getterName).accessibleFrom(qual.tpe.widenIfUnstable, superAccess = True)
                # to reset Local

                if (getterDenot.exists): qual.select(TermRef(qual.tpe, getterName, getterDenot)) else: EmptyTree

            if not meth.isClassConstructor:
                res = selectGetter(receiver)
                if res.isEmpty and meth.`is`(Given):
                    classSym = meth.info.finalResultType.typeSymbol
                    if classSym.isClass and classSym.isAllOf(Given | Synthetic):
                        # `meth` is an implicit wrapper: the `given def` desugared from a
                        # `given C(...)` or `given C with ...` by  `desugar#classDef`.
                        # Therefore, we can try to look for the default getters of the
                        # constructor of the `given class`. We find it via the `given
                        # def`'s result type. See #20088 and associated test cases.
                        classRefTree = receiver.select(classSym)
                        constructorSym = classSym.primaryConstructor.asTerm
                        findDefaultGetter(constructorSym, classRefTree, idx)
                    else: res
                else: res
            else:
                # default getters for class constructors are found in the companion object
                cls = meth.owner
                companion = cls.companionModule
                if companion.isTerm:
                    prefix = receiver.tpe.baseType(cls).normalizedPrefix
                    if prefix.exists: selectGetter(ref(TermRef(prefix, companion.asTerm))) else: EmptyTree
                else: EmptyTree
    end findDefaultGetter

    private def spliceMeth(meth: Tree, app: Tree)(using Context): Tree =
        """ Splice new method reference `meth` into existing application `app`"""
        match app:
        case Apply(fn, args0):
            def duplicateByNameArg(arg: Tree, formal: Type): Tree =
                if formal.isByName:
                    # Default getter calls reuse by-name argument trees. If that argument contains
                    # local definitions, reusing the same tree would duplicate the same symbols.
                    # Use a fresh copy of those symbols here.
                    # see https://github.com/scala/scala3/issues/2939
                    new TreeTypeMap(oldOwners = ctx.owner :: Nil, newOwners = ctx.owner :: Nil).transform(arg)
                else: arg

            args =
                match fn.tpe.widen:
                case (mt: MethodType): args0.zipWithConserve(mt.paramInfos)(duplicateByNameArg)
                case _: args0

            # Constructors written with a leading implicit parameter list are normalized
            # to have one leading non-implicit parameter list. See NamerOps.normalizeIfConstructor.
            # However, a default getter for the implicit parameter will not reflect the augmented signature.
            # If leading empty args is detected for this case, but the default arg getter isNullaryMethod,
            # then the empty args are supplied as usual: $lessinit$greater$default$1()
            #
            if args == Nil and not fn.isInstanceOf[Apply] and app.tpe.isImplicitMethod and fn.symbol.isConstructor and not meth.tpe.widen.isNullaryMethod:
                meth
            else: spliceMeth(meth, fn).appliedToArgs(args)
        case TypeApply(fn, targs):
            # Note: It is important that the type arguments `targs` are passed in new trees
            # instead of being spliced in literally. Otherwise, a type argument to a default
            # method could be constructed as the definition site of the type variable for
            # that default constructor. This would interpolate type variables too early,
            # causing lots of tests (among them tasty_unpickleScala2) to fail.
            #
            # The test case is in i1757.scala. Here we have a variable `s` and a method `cpy`
            # defined like this:
            #
            #      var s
            #      def cpy[X](b: List[Int] = b): B[X] = new B[X](b)
            #
            # The call `s.cpy()` then gets expanded to
            #
            #      { val $1$: B[Int] = this.s
            #        $1$.cpy[X']($1$.cpy$default$1[X']
            #      }
            #
            # A type variable gets interpolated if it does not appear in the type
            # of the current tree and the current tree contains the variable's "definition".
            # Previously, the polymorphic function tree to which the variable was first added
            # was taken as the variable's definition. But that fails here because that
            # tree was `s.cpy` but got transformed into `$1$.cpy`. We now take the type argument
            # [X'] of the variable as its definition tree, which is more robust. But then
            # it's crucial that the type tree is not copied directly as argument to
            # `cpy$default$1`. If it was, the variable `X'` would already be interpolated
            # when typing the default argument, which is too early.
            spliceMeth(meth, fn).appliedToTypeTrees:
                targs.map(targ => TypeTree(targ.tpe, inferred = True).withSpan(targ.span))
        case _: meth

    def defaultArgument(fn: Tree, n: Int, testOnly: Boolean)(using Context): Tree =
        getter = findDefaultGetter(fn, n, testOnly)
        if getter.isEmpty: getter else: spliceMeth(getter.withSpan(fn.span), fn)

    def retypeSignaturePolymorphicFn(fun: Tree, methType: Type)(using Context): Tree =
        sym1 = fun.symbol
        flags2 = sym1.flags | NonMember  # ensures Select typing doesn't let TermRef#withPrefix revert the type
        sym2 = sym1.copy(info = methType, flags = flags2)  # symbol not entered, to avoid overload resolution problems
        fun.withType(sym2.termRef)

    def stripImplicit(tp: Type, wildcardOnly: Boolean = False)(using Context): Type =
        """ Drop any leading implicit parameter sections"""
        match tp:
        case (mt: MethodType) if mt.isImplicitMethod: stripImplicit(resultTypeApprox(mt, wildcardOnly))
        # can't use TypeParamRefs for parameter references in `resultTypeApprox`
        # since their bounds can refer to type parameters in `pt` that are not
        # bound by the constraint. This can lead to hygiene violations if subsequently
        # `pt` itself is added to the constraint. Test case is run/enrich-gentraversable.scala.
        case (pt: PolyType):
            pt.derivedLambdaType(pt.paramNames, pt.paramInfos, stripImplicit(pt.resultType, wildcardOnly = True)).asInstanceOf[PolyType].flatten
        case _: tp

trait Applications extends Compatibility:
    val self: Typer & Dynamic
    private val _self_ : {self} = self
    from .Applications import *
    from .tpd import cpy as _, *
    from .untpd import cpy

    abstract class Application[Arg](methRef: TermRef, funType: Type, args: List[Arg], resultType: Type)(using Context):
        """ @tparam Arg       the type of arguments, could be tpd.Tree, untpd.Tree, or Type
            @param methRef    the reference to the method of the application
            @param funType    the type of the function part of the application
            @param args       the arguments of the application
            @param resultType the expected result type of the application
        """
        type TypedArg
        """ The type of typed arguments: either tpd.Tree or Type"""

        def applyKind: ApplyKind
        """ The kind of application that gets typed"""

        #[protected]# def typedArg(arg: Arg, formal: Type): TypedArg
        """ Given an original argument and the type of the corresponding formal
            parameter, produce a typed argument.
        """

        #[protected]# def treeToArg(arg: Tree): Arg
        """ Turn a typed tree into an argument"""

        #[protected]# def addArg(arg: TypedArg, formal: Type): Unit
        """ Check that argument corresponds to type `formal` and
            possibly add it to the list of adapted arguments
        """

        #[protected]# def isSpreadArg(arg: Arg): Boolean
        """ Is this an argument of the form `expr*` or a RepeatedParamType
            derived from such an argument?
        """

        #[protected]# def makeVarArg(n: Int, elemFormal: Type): Unit
        """ If constructing trees, turn last `n` processed arguments into a
            `SeqLiteral` tree with element type `elemFormal`.
        """

        #[protected]# def harmonizeArgs(args: List[TypedArg]): List[TypedArg]
        """ If all `args` have primitive numeric types, make sure it's the same one"""

        #[protected]# def fail(msg: => Message, arg: Arg): Unit
        """ Signal failure with given message at position of given argument"""

        #[protected]# def fail(msg: => Message): Unit
        """ Signal failure with given message at position of the application itself"""

        #[protected]# def appPos: SrcPos

        #[protected]# def normalizedFun: Tree
        """ The current function part, which might be affected by lifting."""

        #[protected]# def typeOfArg(arg: TypedArg): Type
        """ The type of the given typed argument."""

        #[protected]# open def liftFun(): Unit = ()
        """ If constructing trees, pull out all parts of the function
            which are not idempotent into separate prefix definitions
        """

        #[protected]# open def needLiftFun: Boolean =
            """ Whether `liftFun` is needed? It is the case if default arguments are used."""
            def requiredArgNum(tp: Type): Int =
                match tp.widen:
                case (funType: MethodType):
                    paramInfos = funType.paramInfos
                    argsNum = paramInfos.size
                    if (argsNum >= 1 and paramInfos.last.isRepeatedParam):
                        # Repeated arguments do not count as required arguments
                        argsNum - 1
                    else: argsNum
                case (funType: PolyType): requiredArgNum(funType.resultType)
                case tp: args.size

            not isAnnotConstr(methRef.symbol) and args.size < requiredArgNum(funType)

        private var _ok := True
        """ A flag signalling that the typechecking the application was so far successful"""

        open def ok: Boolean = _ok
        open def ok_=(x: Boolean): Unit = _ok := x

        @threadUnsafe open lazy val methType: Type =
            """ The function's type after widening and instantiating polytypes
                with TypeParamRefs in constraint set
            """
            def rec(t: Type): Type =
                match t.widen:
                case (funType: MethodType): funType
                case (funType: PolyType): rec(instantiateWithTypeVars(funType))
                case tp: tp

            rec(liftedFunType)

        @threadUnsafe open lazy val liftedFunType: Type =
            if (needLiftFun):
                liftFun()
                normalizedFun.tpe
            else: funType

        @threadUnsafe open lazy val orderedArgs: List[Arg] =
            """ The arguments re-ordered so that each named argument matches the
                same-named formal parameter.
            """
            if (hasNamedArg(args)): reorder(args.asInstanceOf[List[untpd.Tree]]).asInstanceOf[List[Arg]]
            else: args

        #[protected]# open def init(): Unit =
            match methType:
            case (methType: MethodType):
                resultApprox = resultTypeApprox(methType)
                sym = methRef.symbol
                if ctx.typerState.isCommittable:
                    # Here we call `resultType` only to accumulate constraints (even if
                    # it fails, we might be able to heal the expression to conform to the
                    # result type) so don't check for views since `viewExists` doesn't
                    # have any side-effect and would only slow the compiler down (cf #14333).
                    NoViewsAllowed.constrainResult(sym, resultApprox, resultType)
                else if not constrainResult(sym, resultApprox, resultType):
                    # Here we actually record that this alternative failed so that
                    # overloading resolution might prune it.
                    fail(TypeMismatch(methType.resultType, resultType, `None`))
                # match all arguments with corresponding formal parameters
                if success: matchArgs(orderedArgs, methType.paramInfos, n = 0)
            case _: if (methType.isError): ok := False else: fail(em"{methString} does not take parameters")

        open def success: Boolean = ok
        """ The application was successful"""

        #[protected]# open def methodType: MethodType = methType.asInstanceOf[MethodType]

        private def methString: String =
            def infoStr = if methType.isErroneous: "" else: i": {methType}"
            i"{err.refStr(methRef)}{infoStr}"

        private type TreeList[T <: Untyped] = List[Trees.Tree[T]]

        open def reorder[T <: Untyped](args: TreeList[T]): TreeList[T] =
            """ Re-order arguments to correctly align named arguments
                Issue errors in the following situations:

                  - "positional after named argument" if a positional argument follows a named
                    argument and one of the following is true:

                      - There is a formal argument before the argument position
                        that has not yet been instantiated with a previous actual argument,
                        (either named or positional), or
                      - The formal parameter at the argument position is also mentioned
                        in a subsequent named parameter.
                  - "parameter already instantiated" if two named arguments have the same name or deprecated alias.
                  - "does not have parameter" if a named parameter does not mention a formal
                    parameter name.
            """
            extension [A](list: List[A]) inline def dropOne = if list.isEmpty: list else: list.tail  # aka list.drop(1)

            extension (dna: Annotation):
                def deprecatedName: Name =
                    dna.argumentConstantStringOrSymbol(0).map(_.toTermName).getOrElse(nme.NO_NAME)

                def since: String =
                    version = dna.argumentConstantString(1).filter(not _.isEmpty)
                    version.map(v => s" (since {v})").getOrElse("")

            val deprecatedNames: Map[Name, Annotation] =
                sym = methRef.symbol
                paramss = if sym.hasAnnotation(defn.MappedAlternativeAnnot): sym.rawParamss else: sym.paramSymss
                match paramss.find(_.exists(_.isTerm)):
                case Some(ps) if ps.exists(_.hasAnnotation(defn.DeprecatedNameAnnot)):
                    ps.flatMap(p => p.getAnnotation(defn.DeprecatedNameAnnot).map(x => (p.name, x))).toMap
                case _: Map.empty

            extension (name: Name):
                def isMatchedBy(usage: Name): Boolean =
                    name == usage or deprecatedNames.get(name).exists(_.deprecatedName == usage)

                def checkDeprecationOf(usage: Name, pos: SrcPos): Unit =
                    if not ctx.isAfterTyper:
                        from .report import deprecationWarning
                        for dna in deprecatedNames.get(name):
                            match dna.deprecatedName:
                            case `name` | nme.NO_NAME if name == usage:
                                deprecationWarning(em"naming parameter {usage} is deprecated{dna.since}", pos)
                            case `usage`:
                                deprecationWarning(em"the parameter name {usage} is deprecated{dna.since}: use {name} instead", pos)
                            case _: ()

                def alternative: Name = deprecatedNames.get(name).map(_.deprecatedName).getOrElse(nme.NO_NAME)

            def handleNamed(pnames: List[Name], args: TreeList[T], nameToArg: Map[Name, Trees.NamedArg[T]], toDrop: Set[Name], missingArgs: Boolean): TreeList[T] =
                """ Reorder the suffix of named args per a list of required names.

                    @param pnames    The list of parameter names that are missing arguments
                    @param args      The list of arguments that are not yet passed, or that are waiting to be dropped
                    @param nameToArg A map from as yet unseen names to named arguments
                    @param toDrop    A set of names that have already been passed as named arguments
                    @param missingArgs true if args were already missing, so error on positional

                    For a well-typed application we have the invariants

                    1. `(args diff toDrop)` can be reordered to match `pnames`
                    2. For every `(name -> arg)` in `nameToArg`, `arg` is an element of `args`

                    Recurse over the parameter names looking for named args to use.
                    If there are no more parameters or no args fit, process the next arg:
                    a named arg may be previously used, or not yet used, or badly named.
                """
                match pnames:
                case pname :: pnames if nameToArg.contains(pname):
                    arg = nameToArg(pname)  # use the named argument for this parameter
                    pname.checkDeprecationOf(pname, arg.srcPos)
                    arg :: handleNamed(pnames, args, nameToArg - pname, toDrop + pname, missingArgs)
                case pname :: pnames if nameToArg.contains(pname.alternative):
                    alt = pname.alternative
                    arg = nameToArg(alt)  # use the named argument for this parameter
                    pname.checkDeprecationOf(alt, arg.srcPos)
                    arg :: handleNamed(pnames, args, nameToArg - alt, toDrop + alt, missingArgs)
                case _:
                    match args:
                    case (NamedArg(aname, _) as arg) :: args as allArgs:
                        if toDrop.contains(aname):
                            # named argument was already picked (using aname), skip it
                            handleNamed(pnames, args, nameToArg, toDrop - aname, missingArgs)
                        else if pnames.nonEmpty and nameToArg.contains(aname):
                            # argument for pname is missing, pass an empty tree; arg may be used later, so keep it
                            genericEmptyTree :: handleNamed(pnames.tail, allArgs, nameToArg, toDrop, missingArgs = True)
                        else:
                            # name not (or no longer) available for named arg
                            def msg =
                                if methodType.paramNames.exists(nm => nm == aname or nm.alternative == aname):
                                    em"parameter {aname} of {methString} is already instantiated"
                                else: em"{methString} does not have a parameter {aname}"

                            fail(msg, arg.asInstanceOf[Arg])
                            arg :: handleNamed(pnames.dropOne, args, nameToArg, toDrop, missingArgs)
                    case arg :: args:
                        if toDrop.nonEmpty or missingArgs: report.error(i"positional after named argument", arg.srcPos)
                        arg :: handleNamed(pnames.dropOne, args, nameToArg, toDrop, missingArgs)  # unnamed argument; pick it
                    case nil:
                        #[ no more args, continue to pick up any preceding named args ]# if pnames.isEmpty: nil else: handleNamed(pnames.dropOne, args = nil, nameToArg, toDrop, missingArgs)

            # Skip prefix of positional args, then handleNamed
            def handlePositional(pnames: List[Name], args: TreeList[T]): TreeList[T] =
                match args:
                case (NamedArg(name, _) as arg) :: args if not pnames.isEmpty and pnames.head.isMatchedBy(name):
                    pnames.head.checkDeprecationOf(name, arg.srcPos)
                    arg :: handlePositional(pnames.tail, args)
                case (_: NamedArg) :: _:
                    nameAssocs =
                        args.collect:
                            case NamedArg(name, _) as arg: (name, arg)

                    handleNamed(pnames, args, nameAssocs.toMap, toDrop = Set.empty, missingArgs = False)
                case arg :: args: arg :: handlePositional(pnames.dropOne, args)
                case nil: nil

            handlePositional(methodType.paramNames, args)
        # end reorder

        open def isJavaAnnotConstr(sym: Symbol): Boolean =
            """ Is `sym` a constructor of a Java-defined annotation?"""
            sym.`is`(JavaDefined) and sym.isConstructor and sym.owner.`is`(JavaAnnotation)

        #[protected]# def isAnnotConstr(sym: Symbol): Boolean =
            """ Is `sym` a constructor of an annotation class, and are we in an
                annotation? If so, we don't lift arguments. See `Mode.InAnnotation`.
            """
            ctx.mode.`is`(Mode.InAnnotation) and sym.isConstructor and sym.owner.isAnnotation

        open def matchArgs(args: List[Arg], formals: List[Type], n: Int): Unit =
            """ Match re-ordered arguments against formal parameters
                @param n   The position of the first parameter in formals in `methType`.
            """
            match formals:
            case formal :: formals1:
                def checkNoVarArg(arg: Arg) =
                    if not ctx.isAfterTyper and isSpreadArg(arg):
                        addendum =
                            if formal.isRepeatedParam:
                                i"it is not the only argument to be passed to the corresponding repeated parameter {formal}"
                            else: i"the corresponding parameter has type {formal} which is not a repeated parameter type"

                        fail(em"Sequence argument type annotation `*` cannot be used here:\n{addendum}", arg)

                def addTyped(arg: Arg): List[Type] =
                    """ Add result of typing argument `arg` against parameter type `formal`.
                        @return  The remaining formal parameter types. If the method is parameter-dependent
                                 this means substituting the actual argument type for the current formal parameter
                                 in the remaining formal parameters.
                    """
                    if not formal.isRepeatedParam: checkNoVarArg(arg)
                    argTyped = typedArg(arg, formal)
                    addArg(argTyped, formal)
                    # need to handle also false dependencies since we generate TypeTrees from
                    # formal parameters in makeVarArg. These are not de-aliased, so they might contain
                    # stray parameter references. Test case is i23266.scala.

                    # `typeOfArg(arg)` could be missing because the evaluation of `arg` produced type errors
                    if methodType.looksParamDependent and typeOfArg(argTyped).exists:
                        formals1.mapconserve(safeSubstParam(_, methodType.paramRefs(n), typeOfArg(argTyped)))
                    else: formals1

                def missingArg(n: Int): Unit = fail(MissingArgument(methodType.paramNames(n), methString))

                def tryDefault(n: Int, args1: List[Arg]): Unit =
                    if not success:
                        missingArg(n)  # fail fast before forcing the default arg tpe, to avoid cyclic errors
                        return
                    sym = methRef.symbol
                    testOnly = self.isInstanceOf[TestApplication[?]]

                    defaultArg =
                        if (isJavaAnnotConstr(sym)):
                            cinfo = sym.owner.asClass.classInfo
                            pname = methodType.paramNames(n)

                            hasDefault =
                                cinfo.member(pname).suchThat(d => d.`is`(Method) and d.hasAnnotation(defn.AnnotationDefaultAnnot)).exists

                            # Use `_` as a placeholder for the default value of an
                            # annotation parameter, this will be recognized by the backend.
                            if (hasDefault): tpd.Underscore(formal) else: EmptyTree
                        else: defaultArgument(normalizedFun, n, testOnly)

                    # a bug allowed empty parens to expand to implicit args: fail empty args for rewrite on migration
                    def canSupplyImplicits =
                        inline def failEmptyArgs: {False} =
                            if self[Application].args.isEmpty:
                                fail(MissingImplicitParameterInEmptyArguments(methodType.paramNames(n), methString))
                            False

                        methodType.isImplicitMethod and (applyKind == ApplyKind.Using or failEmptyArgs)

                    if not defaultArg.isEmpty:
                        if methodType.isImplicitMethod and ctx.mode.`is`(Mode.ImplicitsEnabled) and not inferImplicitArg(formal, appPos.span).tpe.isError:
                            report.warning(DefaultShadowsGiven(methodType.paramNames(n)), appPos)
                        match defaultArg.tpe.widen:
                        case (_: MethodOrPoly) if testOnly: matchArgs(args1, formals1, n + 1)
                        case _: matchArgs(args1, addTyped(treeToArg(defaultArg)), n + 1)
                    else if (methodType.isContextualMethod or canSupplyImplicits) and ctx.mode.`is`(Mode.ImplicitsEnabled):
                        implicitArg = implicitArgTree(formal, appPos.span)
                        matchArgs(args1, addTyped(treeToArg(implicitArg)), n + 1)
                    else: missingArg(n)

                if (formal.isRepeatedParam):
                    match args:
                    case arg :: Nil if isSpreadArg(arg): addTyped(arg)
                    case (Typed(Literal(Constant(None)), _) as arg) :: Nil if ctx.isAfterTyper: addTyped(arg)
                    case _:
                        elemFormal = formal.widenExpr.argTypesLo.head
                        typedVarArgs = mutable.Set.empty[TypedArg]

                        typedArgs =
                            harmonic(harmonizeArgs, elemFormal):
                                args.map: arg =>
                                    if isSpreadArg(arg):
                                        if not Feature.enabled(Feature.multiSpreads) or ctx.isAfterTyper: checkNoVarArg(arg)
                                        typedArg(arg, formal).tap(typedVarArgs += _)
                                    else: typedArg(arg, elemFormal)

                        typedArgs.foreach(targ => addArg(targ, if typedVarArgs.contains(targ): formal else: elemFormal))
                        makeVarArg(args.length, elemFormal)
                else:
                    match args:
                    case EmptyTree :: args1: tryDefault(n, args1)
                    case arg :: args1: matchArgs(args1, addTyped(arg), n + 1)
                    case nil: tryDefault(n, args)
            case nil:
                match args:
                case arg :: args1:
                    def msg =
                        match arg:
                        case untpd.Tuple(Nil) if applyKind == ApplyKind.InfixTuple and funType.widen.isNullaryMethod:
                            em"can't supply unit value with infix notation because nullary {methString} takes no arguments; use dotted invocation instead: (...).{methRef.name}()"
                        case _: em"too many arguments for {methString}"

                    fail(msg, arg)
                case nil: ()

    enum ArgMatch:
        """ The degree to which an argument has to match a formal parameter"""
        case Compatible  # argument is compatible with formal
        case CompatibleCAP  # capture-converted argument is compatible with formal

    abstract class TestApplication[Arg](methRef: TermRef, funType: Type, args: List[Arg], resultType: Type, argMatch: ArgMatch)(using Context) extends Application[Arg](methRef, funType, args, resultType):
        """ Subclass of Application for the cases where we are interested only
            in a "can/cannot apply" answer, without needing to construct trees or
            issue error messages.
        """
        type TypedArg = Arg
        type Result = Unit
        open def applyKind = ApplyKind.Regular

        #[protected]# open def argOK(arg: TypedArg, formal: Type): Boolean =
            match argType(arg, formal):
            case (ref: TermRef) if ref.denot.isOverloaded:
                # in this case we could not resolve overloading because no alternative
                # matches expected type
                False
            case argtpe:
                argtpe1 = argtpe.widen

                def SAMargOK =
                    defn.isFunctionNType(argtpe1) and formal.matchWith:
                        case SAMType(samMeth, samParent): argtpe <:< samMeth.toFunctionType(isJava = samParent.classSymbol.`is`(JavaDefined))
                        case _: False

                # For overload resolution, allow arguments with wildcard type parameters to match
                # formal parameters. This handles cases where isCompatible fails because the
                # argument type has wildcards in positions where the formal type has concrete types
                # or type variables.
                #
                # In the example below, the non-varargs overload (1) should be preferred.
                # While Class[? <: Object] is not a subtype of Class[T],
                # for applicability we check if the wildcard's bounds are compatible with the formal.
                #
                # ```scala
                # def blub[T](a: Class[? <: T]): String = "a" // (1)
                # def blub[T](a: Class[T], ints: Int*): String = "b" (2)
                # blub(classOf[Object])  // classOf[Object]: Class[? <: Object]
                # ```
                #
                # The case where argtpe has wildcard type isn't handled by isCompatible:
                # When (where Class is invariant): (1)
                # - formal = Class[? <: String]
                # - argtpe = Class[String]
                # isCompatible returns true because Class[String] <:< Class[? <: String] (String is a valid "some T <: String").
                # On the other hand, when (2)
                # - formal = Class[String]
                # - argtpe = Class[? <: String]
                # isCompatible returns false because Class[? <: String] <:< Class[String] doesn't hold.
                #
                # However, for overload resolution, we want to check applicability:
                # "could this work with some type instantiation?" (yes, if ? = String)
                def wildcardArgOK =
                    match argtpe.stripNull():
                    case AppliedType(tycon1, args1) as at if at.hasWildcardArg:
                        match formal.stripNull():
                        case AppliedType(tycon2, args2) if tycon1 =:= tycon2 and args1.length == args2.length:
                            # We need to handle all 4 cases, in addition to
                            # `case (TypeBounds(_, hi), formal)` case where arg has wildcard, and formal is concrete:
                            # because if argtpe has a wildcard type, and formal has concrete at the same position,
                            # isComptible immediately returns false:
                            # In the example below, argtpe = Codec[?, String, ? <: Format]
                            # and formal = Codec[L, H, F <: Format].
                            # isCompatible immediately returns false, because of the first type arguments.
                            # wildcardArgOK needs to handle all combinations of TypeBounds on argtpe and formal.
                            #
                            # ```scala
                            # trait Format
                            # trait Codec[L, H, F <: Format]  // invariant
                            #
                            # def decode[L, H](codec: Codec[L, H, ? <: Format]): Int = 1
                            # def decode[L, H](other: String): Int = 2
                            # decode(null: Codec[?, String, ? <: Format]) // should return 1
                            # ```
                            args1.lazyZip(args2).forall:
                                case (arg: TypeBounds, formal: TypeBounds):
                                    (formal.lo `relaxed_<:<` arg.lo) and (arg.hi `relaxed_<:<` formal.hi)
                                case (TypeBounds(_, hi), formal): hi `relaxed_<:<` formal
                                case (arg, formal: TypeBounds): (formal.lo `relaxed_<:<` arg) and (arg `relaxed_<:<` formal.hi)
                                case (a, b): a =:= b
                        case _: False
                    case _: False

                # Only allow SAM-conversion to PartialFunction if implicit conversions
                # are enabled. This is necessary to avoid ambiguity between an overload
                # taking a PartialFunction and one taking a Function1 because
                # PartialFunction extends Function1 but Function1 is SAM-convertible to
                # PartialFunction. Concretely, given:
                #
                #   def foo(a: Int => Int): Unit = println("1")
                #   def foo(a: PartialFunction[Int, Int]): Unit = println("2")
                #
                # - `foo(x => x)` will print 1, because the PartialFunction overload
                #   won't be seen as applicable in the first call to
                #   `resolveOverloaded`, this behavior happens to match what Java does
                #   since PartialFunction is not a SAM type according to Java
                #   (`isDefined` is abstract).
                # - `foo { case x if x % 2 == 0 => x }` will print 2, because both
                #    overloads are applicable, but PartialFunction is a subtype of
                #    Function1 so it's more specific.
                isCompatible(argtpe, formal) or wildcardArgOK or (not formal.isRef(defn.PartialFunctionClass) or ctx.mode.`is`(Mode.ImplicitsEnabled)) and SAMargOK or argMatch == ArgMatch.CompatibleCAP and:
                    argtpe1 = argtpe.widen
                    captured = captureWildcardsCompat(argtpe1, formal.widenExpr)
                    captured `ne` argtpe1

        #[protected]# def argType(arg: Arg, formal: Type): Type
        """ The type of the given argument"""

        open def typedArg(arg: Arg, formal: Type): Arg = arg
        def addArg(arg: TypedArg, formal: Type): Unit = ok := ok & argOK(arg, formal)
        open def makeVarArg(n: Int, elemFormal: Type): Unit = ()
        open def fail(msg: => Message, arg: Arg): Unit = ok := False
        open def fail(msg: => Message): Unit = ok := False
        open def appPos: SrcPos = NoSourcePosition
        @threadUnsafe open lazy val normalizedFun: Tree = ref(methRef, needLoad = False)
        init()

    open class ApplicableToTrees(methRef: TermRef, args: List[Tree], resultType: Type, argMatch: ArgMatch)(using Context) extends TestApplication(methRef, methRef.widen, args, resultType, argMatch):
        """ Subclass of Application for applicability tests with type arguments and value
            argument trees.
        """
        open def argType(arg: Tree, formal: Type): Type =
            if untpd.isContextualClosure(arg) and defn.isContextFunctionType(formal): arg.tpe
            else: normalize(arg.tpe, formal)

        open def treeToArg(arg: Tree): Tree = arg
        open def isSpreadArg(arg: Tree): Boolean = tpd.isSpread(arg)
        open def typeOfArg(arg: Tree): Type = arg.tpe
        open def harmonizeArgs(args: List[Tree]): List[Tree] = harmonize(args)

    open class ApplicableToTypes(methRef: TermRef, args: List[Type], resultType: Type, argMatch: ArgMatch)(using Context) extends TestApplication(methRef, methRef, args, resultType, argMatch):
        """ Subclass of Application for applicability tests with value argument types."""
        open def argType(arg: Type, formal: Type): Type = arg
        open def treeToArg(arg: Tree): Type = arg.tpe
        open def isSpreadArg(arg: Type): Boolean = arg.isRepeatedParam
        open def typeOfArg(arg: Type): Type = arg
        open def harmonizeArgs(args: List[Type]): List[Type] = harmonizeTypes(args)

    abstract class TypedApply[T <: Untyped](app: untpd.Apply, fun: Tree, methRef: TermRef, args: List[Trees.Tree[T]], resultType: Type, override open val applyKind: ApplyKind)(using Context) extends Application(methRef, fun.tpe, args, resultType):
        """ Subclass of Application for type checking an Apply node, where
            types of arguments are either known or unknown.
        """
        type TypedArg = Tree
        open def isSpreadArg(arg: Trees.Tree[T]): Boolean = untpd.isSpread(arg)
        private var typedArgBuf := new mutable.ListBuffer[Tree]
        private var liftedDefs: mutable.ListBuffer[Tree] | Null := None
        private var myNormalizedFun: Tree := fun
        init()
        open def typeOfArg(arg: tpd.Tree): Type = arg.tpe

        open def addArg(arg: Tree, formal: Type): Unit =
            typedArg = adapt(arg, formal.widenExpr)
            typedArgBuf += typedArg
            ok := ok & (not typedArg.tpe.isError)

        open def makeVarArg(n: Int, elemFormal: Type): Unit =
            args = typedArgBuf.takeRight(n).toList
            typedArgBuf.dropRightInPlace(n)
            elemTpe = elemFormal.normalizedTupleType
            elemtpt = TypeTree(elemTpe, inferred = True)

            def wrapSpread(arg: Tree): Tree =
                match arg:
                case Typed(argExpr, tpt) if tpt.tpe.isRepeatedParam: spread(argExpr, elemtpt)
                case _: arg

            args1 = args.mapConserve(wrapSpread)
            seqLit = SeqLiteral(args1, elemtpt)
            if args1 `ne` args: seqLit.putAttachment(HasSpreads, ())
            typedArgBuf += seqToRepeated(seqLit)

        open def harmonizeArgs(args: List[TypedArg]): List[Tree] =
            # harmonize args only if resType depends on parameter types
            if (isFullyDefined(methodType.resType, ForceDegree.none)): args else: harmonize(args)

        override open def appPos: SrcPos = app.srcPos

        open def fail(msg: => Message, arg: Trees.Tree[T]): Unit =
            report.error(msg, arg.srcPos)
            ok := False

        open def fail(msg: => Message): Unit =
            report.error(msg, app.srcPos)
            ok := False

        open def normalizedFun: Tree = myNormalizedFun

        private def lifter(using Context) =
            if (methRef.symbol.hasDefaultParams): LiftComplex else: LiftImpure

        override open def liftFun(): Unit =
            if (liftedDefs == None):
                lds = new mutable.ListBuffer[Tree]
                liftedDefs := lds
                myNormalizedFun := lifter.liftApp(lds, myNormalizedFun)

        private def firstDiff[T <: Trees.Tree[?]](xs: List[T], ys: List[T], n: Int = 0): Int =
            """ The index of the first difference between lists of trees `xs` and `ys`
                -1 if there are no differences.
            """
            match xs:
            case x :: xs1:
                match ys:
                case y :: ys1: if (x `ne` y): n else: firstDiff(xs1, ys1, n + 1)
                case nil: n
            case nil:
                match ys:
                case y :: ys1: n
                case nil: -1

        private def sameSeq[T <: Trees.Tree[?]](xs: List[T], ys: List[T]): Boolean = firstDiff(xs, ys) < 0

        open def isSafeArg(arg: Tree) =
            """ An argument is safe if it is a pure expression or a default getter call
                If all arguments are safe, no reordering is necessary
            """
            isPureExpr(arg)
            or arg.isInstanceOf[RefTree | Apply | TypeApply] and arg.symbol.name.`is`(DefaultGetterName)

        open def defaultsAddendum(args: List[Tree]): Unit =
            def usesDefault(arg: Tree): Boolean =
                match arg:
                case TypeApply(Select(_, name), _): name.`is`(DefaultGetterName)
                case Apply(Select(_, name), _): name.`is`(DefaultGetterName)
                case Apply(fun, _): usesDefault(fun)
                case _: False

            ctx.reporter.mapBufferedMessages:
                case (dia: Diagnostic.Error):
                    match dia.msg:
                    case (msg: TypeMismatch) if msg.inTree.exists(t => args.exists(arg => arg.span == t.span and usesDefault(arg))):
                        noteText = i"Error occurred in an application involving default arguments."
                        explained = i"Expanded application: {cpy.Apply(app)(normalizedFun, args)}"
                        Diagnostic.Error(msg.append(s"\n{noteText}").appendExplanation(s"\n\n{explained}"), dia.pos)
                    case msg: dia
                case dia: dia

        open val result: Tree =
            var typedArgs := typedArgBuf.toList
            def app0 = cpy.Apply(app)(normalizedFun, typedArgs)  # needs to be a `def` because typedArgs can change later

            app1 =
                if not success:
                    if typedArgs.exists(_.tpe.isError): defaultsAddendum(typedArgs)
                    app0.withType(UnspecifiedErrorType)
                else:
                    if isJavaAnnotConstr(methRef.symbol):
                        # #19951 Make sure all arguments are NamedArgs for Java annotations
                        if typedArgs.exists(not _.isInstanceOf[NamedArg]):
                            typedArgs :=
                                typedArgs.lazyZip(methType.asInstanceOf[MethodType].paramNames).map:
                                    case (arg: NamedArg, _): arg
                                    case (arg, name): NamedArg(name, arg)
                    else if not isAnnotConstr(methRef.symbol) and not sameSeq(args, orderedArgs) and not typedArgs.forall(isSafeArg):
                        # need to lift arguments to maintain evaluation order in the
                        # presence of argument reorderings.
                        # (never do this for Java annotation constructors, hence the 'else if')

                        liftFun()
                        # lift arguments in the definition order
                        argDefBuf = mutable.ListBuffer.empty[Tree]
                        typedArgs := lifter.liftArgs(argDefBuf, methType, typedArgs)

                        # Lifted arguments ordered based on the original order of typedArgBuf and
                        # with all non-explicit default parameters at the end in declaration order.
                        orderedArgDefs =
                            # Indices of original typed arguments that are lifted by liftArgs
                            impureArgIndices =
                                typedArgBuf.lazyZip(methodType.paramInfos).zipWithIndex.collect:
                                    case ((arg, tp), idx) if lifter.wouldLift(arg, tp): idx

                            def position(arg: Trees.Tree[T]) =
                                i = args.indexOf(arg)
                                if (i >= 0): i else: orderedArgs.length

                            # The original indices of all ordered arguments, as an array
                            originalIndices = orderedArgs.map(position).toArray
                            # Assuming stable sorting all non-explicit default parameters will remain in the end with the same order
                            defaultParamIndex = typedArgs.size

                            # A map from lifted argument index to the corresponding position in the original argument list
                            def originalIndex(n: Int) =
                                if (n < originalIndices.length): originalIndices(n) else: orderedArgs.length

                            scala.util.Sorting.stableSort[(Tree, Int), Int](argDefBuf.zip(impureArgIndices), (arg, idx) => originalIndex(idx)).map:
                                _._1

                        liftedDefs.nn ++= orderedArgDefs
                    if (sameSeq(typedArgs, args)): #[ trick to cut down on tree copying ]# typedArgs := args.asInstanceOf[List[Tree]]
                    assignType(app0, normalizedFun, typedArgs)

            wrapDefs(liftedDefs, app1)

    open class ApplyToUntyped(app: untpd.Apply, fun: Tree, methRef: TermRef, proto: FunProto, resultType: Type)(using Context) extends TypedApply(app, fun, methRef, proto.args, resultType, proto.applyKind):
        """ Subclass of Application for type checking an Apply node with untyped arguments."""
        open def typedArg(arg: untpd.Tree, formal: Type): TypedArg = proto.typedArg(arg, formal)
        open def treeToArg(arg: Tree): untpd.Tree = untpd.TypedSplice(arg)

    open class ApplyToTyped(app: untpd.Apply, fun: Tree, methRef: TermRef, args: List[Tree], resultType: Type, applyKind: ApplyKind)(using Context) extends TypedApply(app, fun, methRef, args, resultType, applyKind):
        """ Subclass of Application for type checking an Apply node with typed arguments."""
        open def typedArg(arg: Tree, formal: Type): TypedArg = arg
        open def treeToArg(arg: Tree): Tree = arg

    open def argCtx(app: untpd.Tree)(using Context): Context =
        """ If `app` is a `this(...)` constructor call, the this-call argument context,
            otherwise the current context.
        """
        if (ctx.owner.isClassConstructor and untpd.isSelfConstrCall(app)): ctx.thisCallArgContext else: ctx

    open def isAcceptedSpuriousApply(fun: Tree, args: List[untpd.Tree])(using Context): Boolean =
        """ Overridden in InlineTyper to accept applications `fun()` of parameterless
            methods `fun` that override some Java-defined method.
        """
        False

    open def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree =
        """ Typecheck application. Result could be an `Apply` node,
            or, if application is an operator assignment, also an `Assign` or
            Block node.
        """
        def realApply(using Context): Tree =
            resultProto =
                match tree.fun:
                case Select(New(tpt), _) if pt.isInstanceOf[ValueType]:
                    if tpt.isType and typedAheadType(tpt).tpe.typeSymbol.typeParams.isEmpty: IgnoredProto(pt) else: pt
                # Don't ignore expected value types of `new` expressions with parameterized type.
                # If we have a `new C()` with expected type `C[T]` we want to use the type to
                # instantiate `C` immediately. This is necessary since `C` might _also_ have using
                # clauses that we want to instantiate with the best available type. See i15664.scala.
                case _: IgnoredProto(pt)

            # Do ignore other expected result types, since there might be an implicit conversion
            # on the result. We could drop this if we disallow unrestricted implicit conversions.
            originalProto = new FunProto(tree.args, resultProto)(self, tree.applyKind)(using argCtx(tree))
            record("typedApply")
            fun1 = typedExpr(tree.fun, originalProto)

            # If adaptation created a tupled dual of `originalProto`, pick the right version
            # (tupled or not) of originalProto to proceed.
            proto =
                if originalProto.hasTupledDual and needsTupledDual(fun1.tpe, originalProto):
                    originalProto.tupledDual
                else: originalProto

            #[ TODO (*) Get rid of this case. It is still syntax-based, therefore unreliable.
             * It is necessary for things like `someDynamic[T](...)`, because in that case,
             * somehow typedFunPart returns a tree that was typed as `TryDynamicCallType`,
             * so clearly with the view that an apply insertion was necessary, but doesn't
             * actually insert the apply!
             * This is probably something wrong in apply insertion, but I (@sjrd) am out of
             * my depth there.
             * In the meantime, this makes tests pass.
            ]#
            def isInsertedApply =
                match fun1:
                case Select(_, nme.apply): fun1.span.isSynthetic
                case TypeApply(Select(_, nme.apply) as sel, _): sel.span.isSynthetic
                case TypeApply(fun, _): not fun.isInstanceOf[Select]  # (*) see explanatory comment
                case _: False

            def simpleApply(fun1: Tree, proto: FunProto)(using Context): Tree =
                """ Type application where arguments come from prototype, and no implicits are inserted"""
                match methPart(fun1).tpe:
                case (funRef: TermRef) if funRef.symbol.isSignaturePolymorphic:
                    # synthesize a method type based on the types at the call site.
                    # one can imagine the original signature-polymorphic method as
                    # being infinitely overloaded, with each individual overload only
                    # being brought into existence as needed
                    originalResultType = funRef.symbol.info.resultType.stripNull()

                    resultType =
                        if not originalResultType.isRef(defn.ObjectClass): originalResultType
                        else:
                            match AvoidWildcardsMap()(proto.resultType.deepenProtoTrans):
                            case SelectionProto(nme.asInstanceOf_, PolyProto(_, castPt), _, _, _) if not Feature.sourceVersion.isAtLeast(SourceVersion.future):
                                # The spec says the call's expected type sets the result type. As the receiver of a cast,
                                # the call has none, but so far the expected type of the cast was used. Deprecated in
                                # CrossVersionChecks.checkSignaturePolymorphicCast.
                                castPt
                            case resTp if isFullyDefined(resTp, ForceDegree.all): resTp
                            case _: defn.ObjectType

                    methType = MethodType(proto.typedArgs().map(_.tpe.widen), resultType)
                    fun2 = Applications.retypeSignaturePolymorphicFn(fun1, methType)
                    simpleApply(fun2, proto)
                case (funRef: TermRef):
                    if isAcceptedSpuriousApply(fun1, tree.args): fun1
                    else:
                        app = ApplyTo(tree, fun1, funRef, proto, pt)
                        convertNewGenericArray(widenEnumCase(postProcessByNameArgs(funRef, app).computeNullable(), pt))
                case _: handleUnexpectedFunType(tree, fun1)

            def tryWithImplicitOnQualifier(fun1: Tree, proto: FunProto)(using Context): Option[Tree] =
                """ Try same application with an implicit inserted around the qualifier of the function
                    part. Return an optional value to indicate success.
                """
                if ctx.mode.`is`(Mode.SynthesizeExtMethodReceiver) or proto.hasErrorArg:
                    # Suppress insertion of apply or implicit conversion on extension method receiver
                    # or if argument is erroneous by itself.
                    `None`
                else:
                    tryInsertImplicitOnQualifier(fun1, proto, ctx.typerState.ownedVars) `flatMap` (fun2 => tryEither(Some(simpleApply(fun2, proto)): Option[Tree])((_, _) => `None`))

            def tryWithUsing(fun1: Tree, proto: FunProto)(using Context): Option[Tree] =
                tryEither(Option(simpleApply(fun1, proto.withApplyKind(ApplyKind.Using))))((_, _) => `None`)

            def maybeAddInsertedApplyNote(failedState: TyperState, fun1: Tree)(using Context): Unit =
                """ If the applied function is an automatically inserted `apply`
                    method and one of its arguments has a type mismatch , append
                    a note to the error message that explains where the required
                    type comes from. See #19680 and associated test case.
                """
                if fun1.symbol.name == nme.apply and fun1.span.isSynthetic:
                    match fun1:
                    case Select(qualifier, _):
                        failedState.reporter.mapBufferedMessages:
                            case (dia: Diagnostic.Error):
                                match dia.msg:
                                case (msg: TypeMismatch):
                                    match msg.inTree:
                                    case Some(arg) if tree.args.exists(_.span == arg.span):
                                        noteText =
                                            i"The required type comes from a parameter of the automatically\n                          |inserted `apply` method of `{qualifier.tpe}`.".stripMargin

                                        Diagnostic.Error(msg.appendExplanation("\n\n" + noteText), dia.pos)
                                    case _: dia
                                case msg: dia
                            case dia: dia
                    case _: ()

            def maybePatchBadParensForImplicit(failedState: TyperState)(using Context): Boolean =
                def rewrite(): Unit =
                    replace = if isInsertedApply: ".apply" else: ""  # x() -> x.apply  # f() -> f where fun1.span.end == tree.span.point
                    rewrites.Rewrites.patch(tree.span.withStart(fun1.span.end), replace)

                var retry := False
                failedState.reporter.mapBufferedMessages:
                    case (err: Diagnostic.Error):
                        match err.msg:
                        case (msg: MissingImplicitParameterInEmptyArguments):
                            mv = MigrationVersion.ImplicitParamsWithoutUsing
                            if mv.needsPatch:
                                retry := True
                                rewrite()
                                Diagnostic.Warning(err.msg, err.pos)
                            else: err
                        case _: err
                    case dia: dia
                retry

            result =
                match fun1.tpe:
                case (err: ErrorType): cpy.Apply(tree)(fun1, proto.typedArgs()).withType(err)
                case TryDynamicCallType:
                    tree1 =
                        match fun1:
                        case Select(_, nme.apply): tree
                        case _: untpd.Apply(fun1, tree.args)

                    typedDynamicApply(tree1, isInsertedApply, pt)
                case _:
                    if (originalProto.isDropped): fun1
                    else if (fun1.symbol == defn.Compiletime_summonFrom):
                        # Special handling of `summonFrom { ... }`.
                        # We currently cannot use a macro for that since unlike other inline methods
                        # summonFrom needs to expand lazily. For instance, in
                        #
                        #    summonFrom {
                        #      case given A[t] =>
                        #        summonFrom:
                        #          case given `t` => ...
                        #    }
                        #
                        # the second `summonFrom` should expand only once the first `summonFrom` is
                        # evaluated and `t` is bound. But normal inline expansion does not behave that
                        # way: arguments to inline function are expanded before the function call.
                        # To make this work using regular inlining, we'd need a way to annotate
                        # an inline function that it should expand only if there are no enclosing
                        # applications of inline functions.
                        match tree.args:
                        case (Match(EmptyTree, cases0) as arg) :: Nil:
                            # Drop parentheses around patterns such as `case (x: T) => ...`
                            def stripParens(pat: untpd.Tree): untpd.Tree =
                                match pat:
                                case untpd.Parens(pat1): stripParens(pat1)
                                case _: pat

                            cases = cases0.mapConserve(cdef => untpd.cpy.CaseDef(cdef)(pat = stripParens(cdef.pat)))
                            cases.foreach:
                                case CaseDef(Typed(_: untpd.Ident, _), _, _): ()  # OK
                                case CaseDef(Bind(_, Typed(_: untpd.Ident, _)), _, _): ()  # OK
                                case CaseDef(Ident(name), _, _) if name == nme.WILDCARD: ()  # Ok
                                case CaseDef(pat, _, _): report.error(UnexpectedPatternForSummonFrom(pat), pat.srcPos)
                            typed(untpd.InlineMatch(EmptyTree, cases).withSpan(tree.span), pt)
                        case _: errorTree(tree, em"argument to summonFrom must be a pattern matching closure")
                    else:
                        tryEither(simpleApply(fun1, proto)): (failedVal, failedState) =>
                            if proto.args.isEmpty and maybePatchBadParensForImplicit(failedState):
                                tryWithUsing(fun1, proto).getOrElse:
                                    # a bug allowed empty parens to expand to implicit args, offer rewrite only on migration,
                                    # then retry with using to emulate the bug since rewrites are ignored on error.

                                    failedState.commit()
                                    failedVal
                            else:
                                def fail =
                                    maybeAddInsertedApplyNote(failedState, fun1)
                                    failedState.commit()
                                    failedVal

                                # Try once with original prototype and once (if different) with tupled one.
                                # The reason we need to try both is that the decision whether to use tupled
                                # or not was already taken but might have to be revised when an implicit
                                # is inserted on the qualifier.
                                tryWithImplicitOnQualifier(fun1, originalProto).getOrElse:
                                    if (proto `eq` originalProto): fail else: tryWithImplicitOnQualifier(fun1, proto).getOrElse(fail)

            if result.tpe.isNothingType:
                nnInfo = result.notNullInfo
                result.withNotNullInfo(nnInfo.terminatedInfo)
            else: result

        def typedOpAssign(using Context): Tree =
            """ Convert expression like

                   e += (args)

                where the lifted-for-assignment version of e is { val xs = es; e' } to

                   { val xs = es; e' = e' + args }
            """
            val (lhs1, name, rhss) =
                match (tree: @unchecked):
                case Apply(Select(lhs, name), rhss): (typedExpr(lhs), name, rhss)
                case Apply(untpd.TypedSplice(Select(lhs1, name)), rhss): (lhs1, name, rhss)
            liftedDefs = new mutable.ListBuffer[Tree]
            lhs2 = untpd.TypedSplice(LiftComplex.liftAssigned(liftedDefs, lhs1))
            assign = untpd.Assign(lhs2, untpd.Apply(untpd.Select(lhs2, name.asSimpleName.dropRight(1)), rhss))
            wrapDefs(liftedDefs, typed(assign))

        app1 =
            if (untpd.isOpAssign(tree)):
                tryEither(realApply): (failedVal, failedState) =>
                    tryEither(typedOpAssign): (_, _) =>
                        failedState.commit()
                        failedVal
            else:
                app =
                    match tree.fun:
                    case _ if ctx.mode.`is`(Mode.Type) and Feature.enabled(Feature.modularity) and not ctx.isAfterTyper:
                        match untpd.methPart(tree.fun):
                        case Select(New(_) as nw, _): typedAppliedConstructorType(nw, tree.args, tree)
                        case _: realApply
                    case untpd.TypeApply(_: untpd.SplicePattern, _) if Feature.quotedPatternsWithPolymorphicFunctionsEnabled:
                        typedAppliedSpliceWithTypes(tree, pt)
                    case (_: untpd.SplicePattern): typedAppliedSplice(tree, pt)
                    case _: realApply

                match app:
                case Apply(Select(left, _) as fn, right :: Nil) if fn.hasType:
                    op = fn.symbol
                    if (op == defn.Any_== or op == defn.Any_!=): checkCanEqual(left, right, app.span)
                case _: ()
                app

        app2 =
            match app1:
            case Apply(Block(stats, fn), args): tpd.cpy.Block(app1)(stats, tpd.cpy.Apply(app1)(fn, args))
            case _: app1

        ConstFold(app2)

    open def ApplyTo(app: untpd.Apply, fun: tpd.Tree, methRef: TermRef, proto: FunProto, resultType: Type)(using Context): tpd.Tree =
        """ Typecheck an Apply node with a typed function and possibly-typed arguments coming from `proto`"""
        typer = ctx.typer
        if (proto.allArgTypesAreCurrent()):
            typer.ApplyToTyped(app, fun, methRef, proto.typedArgs(), resultType, proto.applyKind).result
        else:
            typer.ApplyToUntyped(app, fun, methRef, proto, resultType)(using fun.nullableInArgContext(using argCtx(app))).result

    #[protected]# open def handleUnexpectedFunType(tree: untpd.Apply, fun: Tree)(using Context): Tree =
        """ Overridden in ReTyper to handle primitive operations that can be generated after erasure"""
        if ctx.reporter.errorsReported: raise TypeError(em"unexpected function type: {methPart(fun).tpe}")
        else:
            raise:
                Error:
                    i"unexpected type.\n  fun = {fun},\n  methPart(fun) = {methPart(fun)},\n  methPart(fun).tpe = {methPart(fun).tpe},\n  tpe = {fun.tpe}"

    open def typedNamedArgs(args: List[untpd.Tree])(using Context): List[NamedArg] =
        args.traverse:
            case NamedArg(id, argtpt) as arg:
                yield:
                    if not Feature.namedTypeArgsEnabled:
                        report.error(
                            em"Named type arguments are experimental,\n              |they must be enabled with a `experimental.namedTypeArguments` language import or setting",
                            arg.srcPos
                        )
                    argtpt1 = typedType(argtpt)
                    cpy.NamedArg(arg)(id, argtpt1).withType(argtpt1.tpe)
            case _: ()

    open def typedTypeApply(tree: untpd.TypeApply, pt: Type)(using Context): Tree =
        if (ctx.mode.`is`(Mode.Pattern)): return errorTree(tree, em"invalid pattern")
        match tree.fun:
        case (_: untpd.SplicePattern) if Feature.quotedPatternsWithPolymorphicFunctionsEnabled:
            return:
                errorTree(tree, em"Implementation restriction: A higher-order pattern must carry value arguments")
        case _: ()
        isNamed = hasNamedArg(tree.args)
        var typedArgs := if (isNamed): typedNamedArgs(tree.args) else: tree.args.mapconserve(typedType(_))
        record("typedTypeApply")
        match typedExpr(tree.fun, PolyProto(typedArgs, pt.ignoreSelectionProto)):
        case (fun: TypeApply) if not ctx.isAfterTyper:
            function = fun.fun
            args = (fun.args ++ tree.args).map(_.show).mkString(", ")
            errorTree(
                tree,
                em"illegal repeated type application\n                            |You might have meant something like:\n                            |{function}[{args}]"
            )
        case typedFn:
            match typedFn.tpe.widen:
            case (pt: PolyType) if typedArgs.length <= pt.paramInfos.length:
                if isNamed:
                    typedArgs :=
                        typedArgs.mapconserve:
                            case NamedArg(name, _) as arg:
                                idx = pt.paramNames.indexOf(name)
                                if idx >= 0: arg.adaptCapSet(pt.paramInfos(idx)) else: arg
                            case arg: arg
                else:
                    typedArgs := typedArgs.zipWithConserve(pt.paramInfos)(_.adaptCapSet(_))
                    if typedFn.symbol == defn.Predef_classOf and typedArgs.nonEmpty:
                        arg = typedArgs.head
                        if not arg.symbol.`is`(Module):
                            #[ Allow `classOf[Foo.type]` if `Foo` is an object ]# checkClassType(arg.tpe, arg.srcPos, traitReq = False, stablePrefixReq = False)
            case _: ()

            def tryDynamicTypeApply(): Tree =
                match typedFn:
                case (typedFn: Select) if not pt.isInstanceOf[FunProto]:
                    typedDynamicSelect(typedFn, typedArgs.map(untpd.TypedSplice(_)), pt)
                case _: tree.withType(TryDynamicCallType)

            if (typedFn.tpe `eq` TryDynamicCallType): tryDynamicTypeApply()
            else: assignType(cpy.TypeApply(tree)(typedFn, typedArgs), typedFn, typedArgs)

    open def convertNewGenericArray(tree: Tree)(using Context): Tree =
        """ Rewrite `new Array[T](....)` if T is an unbounded generic to calls to newGenericArray.
            It is performed during typer as creation of generic arrays needs a classTag.
            we rely on implicit search to find one.
        """
        match tree:
        case Apply(TypeApply(tycon, (targ :: Nil) as targs), args) if tycon.symbol == defn.ArrayConstructor:
            fullyDefinedType(tree.tpe, "array", tree.srcPos)
            if TypeErasure.isGenericArrayArg(targ.tpe):
                ref(defn.DottyArraysModule).select(defn.newGenericArrayMethod).withSpan(tree.span).appliedToTypeTrees(targs).appliedToTermArgs:
                    args
            else: tree
        case _: tree

    open def isUnary(tp: Type, skipImplicit: Boolean)(using Context): Boolean =
        """ Is `tp` a unary function type or an overloaded type with only unary function
            types as alternatives?
            If `skipImplicit` is true, leading implicit parameter sections are
            skipped first.
        """
        match tp.stripPoly:
        case (mt: MethodType):
            if skipImplicit and mt.isImplicitMethod: isUnary(tp.resultType, skipImplicit)
            else:
                match mt.paramInfos:
                case ptype :: Nil: not ptype.isRepeatedParam
                case _: False
        case (tp: TermRef): tp.denot.alternatives.forall(alt => isUnary(alt.info, skipImplicit))
        case _: False

    open def needsTupledDual(funType: Type, pt: FunProto)(using Context): Boolean =
        """ Should we tuple or untuple the argument before application?
            If auto-tupling is enabled then

             - we tuple n-ary arguments where n > 0 if the function consists
               only of unary alternatives
             - we untuple tuple arguments of infix operations if the function
               does not consist only of unary alternatives.
        """
        skipImplicit = pt.applyKind != ApplyKind.Using
        match pt.args:
        case untpd.Tuple(elems) :: Nil:
            elems.length > 1 and pt.applyKind == ApplyKind.InfixTuple and not isUnary(funType, skipImplicit)
        case args:
            args.lengthCompare(1) > 0 and isUnary(funType, skipImplicit) and Feature.autoTuplingEnabled

    open def widenEnumCase(tree: Tree, pt: Type)(using Context): Tree =
        """ If `tree` is a complete application of a compiler-generated `apply`
            or `copy` method of an enum case, widen its type to the underlying
            type by means of a type ascription, as long as the widened type is
            still compatible with the expected type.
            The underlying type is the intersection of all class parents of the
            original type.
        """
        sym = tree.symbol
        def isEnumCopy = sym.name == nme.copy and sym.owner.isEnumCase
        def isEnumApply = sym.name == nme.apply and sym.owner.linkedClass.isEnumCase
        if sym.`is`(Synthetic) and (isEnumApply or isEnumCopy) and tree.tpe.classSymbol.isEnumCase and tree.tpe.widen.isValueType:
            widened =
                TypeComparer.dropTransparentTraits(tree.tpe.parents.reduceLeft(TypeComparer.andType(_, _)), pt)

            if widened <:< pt: Typed(tree, TypeTree(widened, inferred = True)) else: tree
        else: tree

    open def saysNotFound(state: TyperState, memberName: Name)(using Context): Boolean =
        """ Does `state` contain a  "NotAMember" or "MissingIdent" message as
            first pending error message? That message would be
            `$memberName is not a member of ...` or `Not found: $memberName`.
            If memberName is empty, any name will do.
        """
        match state.reporter.pendingMessages:
        case dia :: _:
            match dia.msg:
            case (msg: NotFoundMsg): memberName.isEmpty or msg.name == memberName
            case _: False
        case _: False

    open def typedUnApply(tree: untpd.Apply, selType0: Type)(using Context): Tree =
        record("typedUnApply")
        val Apply(qual, unadaptedArgs) = tree

        # If the selector type is a tuple, then try using the element types from the tree if it's itself a tuple,
        # e.g., if `(a: Any, b: Any)` is matched with `x @ (_, y: Int)` then `x` should be of type `(Any, Int)`
        selType =
            match selType0:
            case AppliedType(selCon, selArgs) if defn.isTupleClass(selCon.typeSymbol) and unadaptedArgs.length == selArgs.length:
                newSelArgs =
                    unadaptedArgs.zip(selArgs).map:
                        case (Typed(_, tpt: AppliedTypeTree), t):
                            # However, we can't do that if the args changed, e.g., if the args were patterns
                            match typed(tpt):
                            case (tpt2: AppliedTypeTree) if tpt.args == tpt2.args: tpt2.tpe
                            case _: t
                        case (_, t): t

                AppliedType(selCon, newSelArgs)
            case st: st.stripNamedTuple

        def notAnExtractor(tree: Tree): Tree =
            # prefer inner errors
            # e.g. report not found ident instead of not an extractor in tests/neg/i2950.scala
            if (not tree.tpe.isError and tree.tpe.isErroneous): tree else: errorTree(tree, NotAnExtractor(qual))

        def reportErrors(tree: Tree, state: TyperState): Tree =
            """ Report errors buffered in state.
                @pre state has errors to report
                If the last reported error states that "unapply" is not a member, report
                the more informative `NotAnExtractor` message instead.
                If the last reported error states that the qualifier was not found, report
                the more informative `ExtractorNotFound` message instead.
            """
            assert(state.reporter.hasErrors)
            if saysNotFound(state, nme.unapply): notAnExtractor(tree)
            else:
                match qual:
                case (qual: Ident) if saysNotFound(state, qual.name):
                    report.error(ExtractorNotFound(qual.name), tree.srcPos)
                    tree
                case _:
                    state.reporter.flush()
                    tree

        def followTypeAlias(tree: untpd.Tree): untpd.Tree =
            """ If this is a term ref tree, try to typecheck with its type name.
                If this refers to a type alias, follow the alias, and if
                one finds a class, reference the class companion module.
            """
            match tree:
            case (tree: untpd.RefTree):
                nestedCtx = ctx.fresh.setNewTyperState()
                ttree = typedType(untpd.rename(tree, tree.name.toTypeName))(using nestedCtx)
                match ttree.tpe:
                case (alias: TypeRef) if alias.info.isTypeAlias and not nestedCtx.reporter.hasErrors:
                    match Inferencing.companionRef(alias):
                    case (companion: TermRef): return untpd.ref(companion).withSpan(tree.span)
                    case _: ()
                case _: ()
            case _: ()
            untpd.EmptyTree

        def trySelectUnapply(qual: untpd.Tree)(fallBack: (Tree, TyperState) => Tree): Tree =
            """ A typed qual.unapply or qual.unapplySeq tree, if this typechecks.
                Otherwise fallBack with (maltyped) qual.unapply as argument
                Note: requires special handling for overloaded occurrences of
                unapply or unapplySeq. We first try to find a non-overloaded
                method which matches any type. If that fails, we try to find an
                overloaded variant which matches one of the argument types.
                In fact, overloaded unapply's are problematic because a non-
                overloaded unapply does *not* need to be applicable to its argument
                whereas overloaded variants need to have a conforming variant.
            """
            # try first for non-overloaded, then for overloaded occurrences
            def tryWithName(name: TermName)(fallBack: (Tree, TyperState) => Tree)(using Context): Tree =
                @tailrec def hasTrailingTypeParams(paramss: List[List[Symbol]], acc: Boolean = False): Boolean =
                    """ Returns `true` if there are type parameters after the last explicit
                        (non-implicit) term parameters list.
                    """
                    match paramss:
                    case Nil: acc
                    case params :: rest:
                        newAcc =
                            match params:
                            case param :: _ if param.isType: True
                            case param :: _ if param.isTerm and not param.isOneOf(GivenOrImplicit): False
                            case _: acc

                        hasTrailingTypeParams(paramss.tail, newAcc)

                def tryWithProto(qual: untpd.Tree, targs: List[Tree], pt: Type)(using Context) =
                    proto = UnapplyFunProto(pt, self)
                    unapp = untpd.Select(qual, name)

                    result =
                        if targs.isEmpty: typedExpr(unapp, proto)
                        else: typedExpr(unapp, PolyProto(targs, proto)).appliedToTypeTrees(targs)

                    if result.symbol.exists and hasTrailingTypeParams(result.symbol.paramSymss):
                        # We don't accept `unapply` or `unapplySeq` methods with type
                        # parameters after the last explicit term parameter because we
                        # can't encode them: `UnApply` nodes cannot take type paremeters.
                        # See #22550 and associated test cases.
                        notAnExtractor(result)
                    else if not result.symbol.exists or result.symbol.name == name or ctx.reporter.hasErrors: result
                    else: notAnExtractor(result)

                # It might be that the result of typedExpr is an `apply` selection or implicit conversion.
                # Reject in this case.

                def tryWithTypeArgs(qual: untpd.Tree, targs: List[Tree])(fallBack: (Tree, TyperState) => Tree): Tree =
                    tryEither(tryWithProto(qual, targs, selType)): (sel, state) =>
                        tryEither(tryWithProto(qual, targs, WildcardType))((_, _) => fallBack(sel, state))

                match qual:
                case TypeApply(qual1, targs):
                    tryWithTypeArgs(qual1, targs.mapconserve(typedType(_))): (t, ts) =>
                        tryWithTypeArgs(qual, Nil)(fallBack)
                case _: tryWithTypeArgs(qual, Nil)(fallBack)
            end tryWithName

            # try first for unapply, then for unapplySeq
            # if both fail, return unapply error, unless that is simply a
            # "not a member", and the unapplySeq error is more refined.
            tryWithName(nme.unapply): (sel, state) =>
                tryWithName(nme.unapplySeq): (sel2, state2) =>
                    if saysNotFound(state, nme.unapply) and not saysNotFound(state2, nme.unapplySeq):
                        fallBack(sel2, state2)
                    else: fallBack(sel, state)

        # If `qual` denotes a Java record class, its class symbol, otherwise None
        def javaRecordClass(qual: untpd.Tree): Option[ClassSymbol] =
            match qual:
            case (qual: untpd.RefTree):
                nestedCtx = ctx.fresh.setNewTyperState()
                typeTree = typedType(untpd.rename(qual, qual.name.toTypeName))(using nestedCtx)
                match typeTree.tpe.classSymbol:
                case (cls: ClassSymbol) if cls.isJavaRecord and not nestedCtx.reporter.hasErrors: Some(cls)
                case _: `None`
            case _: `None`

        def javaRecordUnapply(recCls: ClassSymbol): Tree =
            """ For Java record, generate synthetic unapply/unapplySeq:
                ```
                  {
                    class $anon:
                      def unapply[...](x: JavaRecord[...]): (T_1, ..., T_n) = (x.f_1(), ..., x.f_n())
                    new $anon
                  }.unapply
                ```
                For a record with no components the result type is `Boolean` and the body is `true`.

                For a vararg record - Rec(T_1, ..., T_n, T*) - generate unapplySeq.
                The vararg component is exposed through `Array.UnapplySeqWrapper`. The result type is:
                - Array.UnapplySeqWrapper[T]                  when n = 0
                - (T_1, ..., T_n, Array.UnapplySeqWrapper[T]) when n > 0
            """
            recType = recCls.typeRef
            val (isVararg, fields) = javaRecordFields(recType)

            def methType(recTp: Type) =
                componentTypes =
                    fields.map(name => recTp.member(name).suchThat(_.paramSymss == List(Nil)).info.resultType)

                resType =
                    # For `Rec()` we do `Boolean`
                    if componentTypes.isEmpty: defn.BooleanType
                    else if isVararg:
                        val defn.ArrayOf(elemType) = componentTypes.last.stripNull().runtimeChecked
                        wrapperType = defn.Array_UnapplySeqWrapper.typeRef.appliedTo(elemType)
                        # For `Rec(T*)` we do `Array.UnapplySeqWrapper[T]`
                        # For `Rec(T1, ..., Tn, T*)` we do `(T1, ..., Tn, Array.UnapplySeqWrapper[T])`
                        if componentTypes.length == 1: wrapperType else: defn.tupleType(componentTypes.init :+ wrapperType)
                    else: defn.tupleType(componentTypes)
                    # For `Rec(T1, ..., Tn)` we do `(T1, ..., Tn)`

                MethodType(List(nme.x_0), List(recTp), resType)

            tparams = recCls.typeParams

            unapplyInfo =
                if tparams.isEmpty: methType(recType)
                else:
                    PolyType(tparams.map(_.name))(
                        pt => tparams.map(_.info.subst(tparams, pt.paramRefs).bounds),
                        pt => methType(recType.appliedTo(pt.paramRefs))
                    )

            methName = if isVararg: nme.unapplySeq else: nme.unapply

            anon =
                AnonClass(ctx.owner, List(defn.ObjectType), coord = tree.span): cls =>
                    unapplySym = newSymbol(cls, methName, Synthetic | Method, unapplyInfo, coord = tree.span).entered

                    unapplyDef =
                        DefDef(unapplySym.asTerm, paramss =>
                            x0 = paramss.last.last
                            def accessor(field: Name) = x0.select(field, _.paramSymss == List(Nil)).appliedToArgs(Nil)
                            if fields.isEmpty: Literal(Constant(True))
                            else if isVararg:
                                lastField = accessor(fields.last)
                                val defn.ArrayOf(lastElemType) = lastField.tpe.stripNull().runtimeChecked

                                lastFieldSeq =
                                    ref(defn.ArrayModule.requiredMethod(nme.unapplySeq)).appliedToType(lastElemType).appliedTo:
                                        lastField

                                if fields.length == 1: lastFieldSeq else: tupleTree(fields.init.map(accessor) :+ lastFieldSeq)
                            else: tupleTree(fields.map(accessor))
                        )

                    List(unapplyDef)

            trySelectUnapply(untpd.TypedSplice(anon))((sel, state) => reportErrors(sel, state))
        end javaRecordUnapply

        def tryJavaRecordUnapply(qual: untpd.Tree)(fallback: => Tree): Tree =
            match javaRecordClass(qual):
            case Some(recCls): javaRecordUnapply(recCls)
            case `None`: fallback

        var unapplyFn :=
            """ Produce a typed qual.unapply or qual.unapplySeq tree, or
                else if this fails follow a type alias and try again.
            """
            trySelectUnapply(qual): (sel, state) =>
                qual1 = followTypeAlias(qual)
                if (qual1.isEmpty): tryJavaRecordUnapply(qual)(reportErrors(sel, state))
                else: trySelectUnapply(qual1)((_, state) => tryJavaRecordUnapply(qual)(reportErrors(sel, state)))

        def inlinedUnapplyFnAndApp(dummyArg: Tree, unapplyAppCall: Tree): (Tree, Tree) =
            """ Inlines the unapply function before the dummy argument

                A call `P.unapply[...](using l1, ..)(`dummy`)(using t1, ..)` becomes
                ```
                {
                  class $anon {
                    def unapply(s: S)(using t1: T1, ..): R =
                      ... // inlined code for: P.unapply[...](using l1, ..)(s)(using t1, ..)
                  }
                  new $anon
                }.unapply(`dummy`)(using t1, ..)
                ```
            """
            def rec(unapp: Tree): (Tree, Tree) =
                match unapp:
                case Dynamic.Unapply(_):
                    report.error(em"Structural unapply is not supported", unapplyFn.srcPos)
                    (unapplyFn, unapplyAppCall)
                case Apply(fn, `dummyArg` :: Nil):
                    inlinedUnapplyFn = withoutMode(Mode.Pattern)(Inlines.inlinedUnapplyFun(fn))
                    (inlinedUnapplyFn, inlinedUnapplyFn.appliedToArgs(`dummyArg` :: Nil))
                case Apply(fn, args):
                    val (fn1, app) = rec(fn)
                    (fn1, tpd.cpy.Apply(unapp)(app, args))

            if unapplyAppCall.symbol.isAllOf(Transparent | Inline): rec(unapplyAppCall)
            else: (unapplyFn, unapplyAppCall)
        end inlinedUnapplyFnAndApp

        def unapplyImplicits(dummyArg: Tree, unapp: Tree): List[Tree] =
            res = List.newBuilder[Tree]

            def loop(unapp: Tree): Unit =
                match unapp:
                case Apply(Apply(unapply, `dummyArg` :: Nil), args2):
                    assert(args2.nonEmpty)
                    res ++= args2
                case Apply(unapply, `dummyArg` :: Nil): ()
                case Inlined(u, _, _): loop(u)
                case Dynamic.Unapply(_): report.error(em"Structural unapply is not supported", unapplyFn.srcPos)
                case Apply(fn, args):
                    assert(args.nonEmpty)
                    loop(fn)
                    res ++= args
                case _: ().assertingErrorsReported

            loop(unapp)
            res.result()
        end unapplyImplicits

        def addBinders(unapp: Tree, bound: List[Symbol]) =
            """ Add a `Bind` node for each `bound` symbol in a type application `unapp`"""
            match unapp:
            case TypeApply(fn, args):
                var remain := bound.toSet

                def addBinder(arg: Tree) =
                    match arg.tpe.stripTypeVar:
                    case (ref: TypeRef) if remain.contains(ref.symbol):
                        remain -= ref.symbol
                        tpd.Bind(ref.symbol, Ident(ref))
                    case _: arg

                tpd.cpy.TypeApply(unapp)(fn, args.mapConserve(addBinder))
            case _: unapp

        match unapplyFn.tpe.widen:
        case (mt: MethodType) if mt.paramInfos.length == 1:
            unapplyArgType = mt.paramInfos.head
            unapp.println(i"unapp arg tpe = {unapplyArgType}, pt = {selType}")

            ownType =
                if selType <:< unapplyArgType:
                    unapp.println(i"case 1 {unapplyArgType} {ctx.typerState.constraint}")
                    fullyDefinedType(unapplyArgType, "pattern selector", tree.srcPos)
                    if selType.isBottomType: unapplyArgType else: selType.dropAnnot(defn.UncheckedAnnot)  # need to drop @unchecked. Just because the selector is @unchecked, the pattern isn't.
                else:
                    if not ctx.mode.`is`(Mode.InTypeTest): checkMatchable(selType, tree.srcPos, pattern = True)
                    # We ignore whether constraining the pattern succeeded.
                    # Constraining only fails if the pattern cannot possibly match,
                    # but useless pattern checks detect more such cases, so we simply rely on them instead.
                    withMode(Mode.GadtConstraintInference)(TypeComparer.constrainPatternType(unapplyArgType, selType))
                    patternBound = maximizeType(unapplyArgType, unapplyFn.span.endPos)
                    if (patternBound.nonEmpty): unapplyFn := addBinders(unapplyFn, patternBound)
                    unapp.println(i"case 2 {unapplyArgType} {ctx.typerState.constraint}")
                    unapplyArgType

            dummyArg = dummyTreeOfType(ownType)
            val (newUnapplyFn, unapplyApp) =
                unapplyAppCall = typedExpr(untpd.TypedSplice(Apply(unapplyFn, dummyArg :: Nil)))
                inlinedUnapplyFnAndApp(dummyArg, unapplyAppCall)

            unapplyPatterns =
                UnapplyArgs(unapplyApp.tpe, unapplyFn, unadaptedArgs, tree.srcPos).typedPatterns(qual, self)

            result =
                assignType(
                    cpy.UnApply(tree)(newUnapplyFn, unapplyImplicits(dummyArg, unapplyApp), unapplyPatterns),
                    ownType
                )

            if (ownType.stripped `eq` selType.stripped) or selType.isBottomType or ownType.isError: result
            else: tryWithTypeTest(Typed(result, TypeTree(ownType)), selType)
        case tp:
            unapplyErr = if (tp.isError): unapplyFn else: notAnExtractor(unapplyFn)
            typedArgsErr = unadaptedArgs.mapconserve(typed(_, defn.AnyType))
            cpy.UnApply(tree)(unapplyErr, Nil, typedArgsErr).withType(unapplyErr.tpe)

    open def typedUnApply(tree: untpd.UnApply, selType: Type)(using Context): UnApply =
        """ A typed unapply hook, can be overridden by re any-typers between frontend
            and pattern matcher.
        """
        raise new UnsupportedOperationException("cannot type check an UnApply node")

    open def typedAppliedConstructorType(nw: untpd.New, args: List[untpd.Tree], tree: untpd.Apply)(using Context) =
        """ Typecheck an applied constructor type – An Apply node in Type mode.
            This expands to the type this term would have if it were typed as an expression.

           e.g.
           ```scala
           // class C(tracked val v: Any)
           val c: C(42) = ???
           ```
        """
        tree1 = typedExpr(tree)
        preciseTp = tree1.tpe.widenSkolems
        classTp = typedType(nw.tpt).tpe

        def classSymbolHasOnlyTrackedParameters =
            not:
                classTp.classSymbol.primaryConstructor.paramSymss.nestedExists: param =>
                    param.isTerm and not param.`is`(Tracked)

        if not preciseTp.isError and not classSymbolHasOnlyTrackedParameters:
            report.warning(OnlyFullyDependentAppliedConstructorType(), tree.srcPos)
        if not preciseTp.isError and (preciseTp `frozen_=:=` classTp):
            report.warning(PointlessAppliedConstructorType(nw.tpt, args, classTp), tree.srcPos)
        TypeTree(preciseTp)

    open def isApplicableMethodRef(methRef: TermRef, args: List[Tree], resultType: Type, keepConstraint: Boolean, argMatch: ArgMatch)(using Context): Boolean =
        """ Is given method reference applicable to argument trees `args`?
            @param  resultType   The expected result type of the application
        """
        def isApp(using Context): Boolean =
            new ApplicableToTrees(methRef, args, resultType, argMatch).success

        if (keepConstraint): isApp else: explore(isApp)

    open def isApplicableMethodRef(methRef: TermRef, args: List[Type], resultType: Type, argMatch: ArgMatch)(using Context): Boolean =
        """ Is given method reference applicable to argument types `args`?
            @param  resultType   The expected result type of the application
        """
        explore(new ApplicableToTypes(methRef, args, resultType, argMatch).success)

    open def isApplicableType(tp: Type, args: List[Tree], resultType: Type, keepConstraint: Boolean)(using Context): Boolean =
        """ Is given type applicable to argument trees `args`, possibly after inserting an `apply`?
            @param  resultType   The expected result type of the application
        """
        onMethod(tp, args.nonEmpty):
            isApplicableMethodRef(_, args, resultType, keepConstraint, ArgMatch.Compatible)

    open def isApplicableType(tp: Type, args: List[Type], resultType: Type)(using Context): Boolean =
        """ Is given type applicable to argument types `args`, possibly after inserting an `apply`?
            @param  resultType   The expected result type of the application
        """
        onMethod(tp, args.nonEmpty)(isApplicableMethodRef(_, args, resultType, ArgMatch.Compatible))

    private def onMethod(tp: Type, followApply: Boolean)(p: TermRef => Boolean)(using Context): Boolean =
        match tp:
        case (methRef: TermRef) if methRef.widenSingleton.isInstanceOf[MethodicType]: p(methRef)
        case (mt: MethodicType): p(mt.narrow())
        case _: followApply and tp.member(nme.apply).hasAltWith(d => p(TermRef(tp, nme.apply, d)))

    open def hasExtensionMethodNamed(tp: Type, xname: TermName, argType: Type, resultType: Type)(using Context) =
        """ Does `tp` have an extension method named `xname` with this-argument `argType` and
            result matching `resultType`?
        """
        def qualifies(mbr: Denotation) =
            mbr.exists
            and isApplicableType(normalize(tp.select(xname, mbr), WildcardType), argType :: Nil, resultType)

        tp.memberBasedOnFlags(xname, required = ExtensionMethod).hasAltWithInline(qualifies)

    open def stripInferrable(tp: Type)(using Context): Type =
        """ Drop any leading type or implicit parameter sections"""
        match tp:
        case (mt: MethodType) if mt.isImplicitMethod: stripInferrable(resultTypeApprox(mt))
        case (pt: PolyType): stripInferrable(pt.resType)
        case _: tp

    open def compareOwner(sym1: Symbol, sym2: Symbol)(using Context): Int =
        """ Compare owner inheritance level.
            @param    sym1 The first owner
            @param    sym2 The second owner
            @return    1   if `sym1` properly derives from `sym2`
                      -1   if `sym2` properly derives from `sym1`
                       0   otherwise
            Module classes also inherit the relationship from their companions. This means,
            if no direct derivation exists between `sym1` and `sym2` also perform the following
            tests:
             - If both sym1 and sym2 are module classes that have companion classes,
               compare the companion classes. Return the result of that comparison,
               provided the module class with the larger companion class does not itself
               inherit implicit members from a base class (#),
             - If one sym is a module class with a companion, and the other is a normal class or trait,
               compare the companion with the other class or trait.

            Condition (#) is necessary to make `compareOwner(_, _) > 0` a transitive relation.
            For instance:

              class A extends B
              object A { given a ... }
              class B
              object B extends C { given b ... }
              class C { given c }

            Then without (#), and taking A$ for the module class of A,
            compareOwner(A$, B$) = 1 and compareOwner(B$, C) == 1,
            but compareOwner(A$, C) == 0.
            Violating transitivity in this way is bad, since it makes implicit search
            outcomes compilation order dependent. E.g. if we compare `b` with `c`
            first, we pick `b`. Then, if we compare `a` and `b`, we pick `a` as
            solution of the search. But if we start with comparing `a` with `c`,
            we get an ambiguity.

            With the added condition (#), compareOwner(A$, B$) == 0.
            This means we get an ambiguity between `a` and `b` in all cases.
        """
        def cls1 = sym1.companionClass
        def cls2 = sym2.companionClass
        if sym1 == sym2: 0
        else if sym1.isSubClass(sym2): 1
        else if sym2.isSubClass(sym1): -1
        else if sym1.`is`(Module) and sym2.`is`(Module):
            r = compareOwner(cls1, cls2)
            if r == 0: 0
            else:
                larger = if r < 0: sym1 else: sym2
                if larger.thisType.implicitMembers.forall(_.symbol.owner == larger): r else: 0
        else if sym1.`is`(Module): compareOwner(cls1, sym2)
        else if sym2.`is`(Module): compareOwner(sym1, cls2)
        else: 0

    enum CompareScheme:
        case Old  # Normal specificity test for overloading resolution (where `preferGeneral` is false)
        # and in mode Scala3-migration when we compare with the old Scala 2 rules.

        case Intermediate  # Intermediate rules: better means specialize, but map all type arguments downwards
        # These are enabled for 3.0-3.5, or if OldImplicitResolution
        # is specified, and also for all comparisons between old-style implicits,

        case New  # New rules: better means generalize, givens (and extensions) always beat implicits
    end CompareScheme

    open def compare(alt1: TermRef, alt2: TermRef, preferGeneral: Boolean = False)(using Context): Int =
        """ Compare two alternatives of an overloaded call or an implicit search.

            @param  alt1, alt2      Non-overloaded references indicating the two choices
            @param  preferGeneral   When comparing two value types, prefer the more general one
                                    over the more specific one iff `preferGeneral` is true.
                                    `preferGeneral` is set to `true` when we compare two given values, since
                                    then we want the most general evidence that matches the target
                                    type. It is set to `false` for overloading resolution, when we want the
                                    most specific type instead.
            @return  1   if 1st alternative is preferred over 2nd
                    -1   if 2nd alternative is preferred over 1st
                     0   if neither alternative is preferred over the other

            Normal symbols are always preferred over constructor proxies. Otherwise,
            an alternative A1 is preferred over an alternative A2 if it wins in a tournament
            that awards one point for each of the following:

             - A1's owner derives from A2's owner.
             - A1's type is more specific than A2's type.

            If that tournament yields a draw, a tiebreak is applied where
            an alternative that takes more implicit parameters wins over one
            that takes fewer.
        """
        trace(i"compare({alt1}, {alt2})", overload):
            record("resolveOverloaded.compare")

            scheme =
                oldResolution = ctx.mode.`is`(Mode.OldImplicitResolution)
                if not preferGeneral or Feature.migrateTo3 and oldResolution: CompareScheme.Old
                else if Feature.sourceVersion.isAtMost(SourceVersion.`3.5`) or oldResolution or alt1.symbol.`is`(Implicit) and alt2.symbol.`is`(Implicit):
                    CompareScheme.Intermediate
                else: CompareScheme.New

            def isAsGood(alt1: TermRef, tp1: Type, alt2: TermRef, tp2: Type): Boolean =
                """ Is alternative `alt1` with type `tp1` as good as alternative
                    `alt2` with type `tp2` ?

                      1. A method `alt1` of type `(p1: T1, ..., pn: Tn)U` is as good as `alt2`
                         if `alt1` is nullary or `alt2` is applicable to arguments (p1, ..., pn) of
                         types T1,...,Tn. If the last parameter `pn` has a vararg type T*, then
                         `alt1` must be applicable to arbitrary numbers of `T` parameters (which
                         implies that it must be a varargs method as well).
                      2. A polymorphic member of type [a1 >: L1 <: U1, ..., an >: Ln <: Un]T is as
                         good as `alt2` of type `tp2` if T is as good as `tp2` under the
                         assumption that for i = 1,...,n each ai is an abstract type name bounded
                         from below by Li and from above by Ui.
                      3. A member of any other type `tp1` is:
                         a. always as good as a method or a polymorphic method.
                         b. as good as a member of any other type `tp2` if `asGoodValueType(tp1, tp2) = true`
                """
                trace(i"isAsGood {tp1} {tp2}", overload):
                    match tp1:
                    case (tp1: MethodType):
                        #[ (1) ]# tp1.paramInfos.isEmpty and tp2.isInstanceOf[LambdaType] or (not alt1.symbol.`is`(ExtensionMethod) or alt2.symbol.`is`(ExtensionMethod)) and:
                            if tp1.isVarArgsMethod:
                                tp2.isVarArgsMethod
                                and isApplicableMethodRef(alt2, tp1.paramInfos.map(_.repeatedToSingle), WildcardType, ArgMatch.Compatible)
                            else: isApplicableMethodRef(alt2, tp1.paramInfos, WildcardType, ArgMatch.Compatible)
                    case (tp1: PolyType):
                        #[ (2) ]# inContext(ctx.fresh.setExploreTyperState()):
                            # Fully define the PolyType parameters so that the infos of the
                            # tparams created below never contain TypeRefs whose underling types
                            # contain uninstantiated TypeVars, this could lead to cycles in
                            # `isSubType` as a TypeVar might get constrained by a TypeRef it's
                            # part of.
                            tp1Params = tp1.newLikeThis(tp1.paramNames, tp1.paramInfos, defn.AnyType)
                            fullyDefinedType(tp1Params, "type parameters of alternative", alt1.symbol.srcPos)
                            tparams = newTypeParams(alt1.symbol, tp1.paramNames, EmptyFlags, tp1.instantiateParamInfos(_))
                            isAsGood(alt1, tp1.instantiate(tparams.map(_.typeRef)), alt2, tp2)
                    case _:  # (3)
                        def compareValues(tp2: Type)(using Context) =
                            isAsGoodValueType(tp1, tp2, alt1.symbol.`is`(Implicit))

                        match tp2:
                        case (tp2: MethodType): True  # (3a)
                        case (tp2: PolyType) if tp2.resultType.isInstanceOf[MethodType]: True  # (3a)
                        case (tp2: PolyType): #[ (3b) ]# explore(compareValues(instantiateWithTypeVars(tp2)))
                        case _: #[ 3b) ]# compareValues(tp2)

            def isAsGoodValueType(tp1: Type, tp2: Type, alt1IsImplicit: Boolean)(using Context): Boolean =
                """ Test whether value type `tp1` is as good as value type `tp2`.
                    Let's abbreviate this to `tp1 <:p tp2`. The behavior depends on the Scala version
                    and mode.

                     - In Scala 2, `<:p` was the same as `<:`. This behavior is still
                       available in 3.0-migration if mode `Mode.OldImplicitResolution` is turned on as well.
                       It is used to highlight differences between Scala 2 and 3 behavior.

                     - In Scala 3.0-3.6, the behavior is as follows: `T <:p U` iff there is an implicit conversion
                       from `T` to `U`, or

                          flip(T) <: flip(U)

                       where `flip` changes covariant occurrences of contravariant type parameters to
                       covariant ones. Intuitively `<:p` means subtyping `<:`, except that all arguments
                       to contravariant parameters are compared as if they were covariant. E.g. given class

                           class Cmp[-X]

                       `Cmp[T] <:p Cmp[U]` if `T <: U`. On the other hand, non-variant occurrences
                       of parameters are not affected. So `T <: U` would imply `Set[Cmp[U]] <:p Set[Cmp[T]]`,
                       as usual, because `Set` is non-variant.

                     - From Scala 3.7, `T <:p U` means `T <: U` or `T` convertible to `U`
                       for overloading resolution (when `preferGeneral is false), and the opposite relation
                       `U <: T` or `U convertible to `T` for implicit disambiguation between givens
                       (when `preferGeneral` is true). For old-style implicit values, the 3.5 behavior is kept.
                       If one of the alternatives is an implicit and the other is a given (or an extension), the implicit loses.

                     - In Scala 3.6 and Scala 3.7-migration, we issue a warning if the result under
                       Scala 3.7 differs wrt to the old behavior up to 3.6.

                    Also and only for given resolution: If a compared type refers to a given or its module class, use
                    the intersection of its parent classes instead.
                """
                if scheme == CompareScheme.Old:
                    # Normal specificity test for overloading resolution (where `preferGeneral` is false)
                    # and in mode Scala3-migration when we compare with the old Scala 2 rules.
                    isCompatible(tp1, tp2)
                else:
                    def prepare(tp: Type) =
                        match tp.stripTypeVar:
                        case (tp: NamedType) if tp.symbol.`is`(Module) and tp.symbol.sourceModule.`is`(Given):
                            tp.widen.widenToParents
                        case _: tp

                    tp1p = prepare(tp1)
                    tp2p = prepare(tp2)
                    if scheme == CompareScheme.Intermediate or alt1IsImplicit:
                        flip =
                            new TypeMap:
                                def apply(t: Type) =
                                    match t:
                                    case AppliedType(tycon, args) as t:
                                        def mapArg(arg: Type, tparam: TypeParamInfo) =
                                            if (variance > 0 and tparam.paramVarianceSign < 0): defn.FunctionNOf(arg :: Nil, defn.UnitType)
                                            else: arg

                                        mapOver(t.derivedAppliedType(tycon, args.zipWithConserve(tycon.typeParams)(mapArg)))
                                    case _: mapOver(t)

                        (flip(tp1p) `relaxed_<:<` flip(tp2p)) or viewExists(tp1, tp2)
                    else: (tp2p `relaxed_<:<` tp1p) or viewExists(tp2, tp1)
            end isAsGoodValueType

            def widenGiven(tp: Type, alt: TermRef): Type =
                """ Widen the result type of synthetic given methods from the implementation class to the
                    type that's implemented. Example

                        given I[X]: T with { ... }

                    This desugars to

                        class I[X] extends T { ... }
                        implicit def I[X]: I[X] = new I[X]

                    To compare specificity we should compare with `T`, not with its implementation `I[X]`.
                    No such widening is performed for given aliases, which are not synthetic. E.g.

                        given J[X]: T = rhs

                    already has the right result type `T`. Neither is widening performed for given
                    objects, since these are anyway taken to be more specific than methods
                    (by condition 3a above).
                """
                match tp:
                case (mt: MethodType) if mt.isImplicitMethod:
                    mt.derivedLambdaType(mt.paramNames, mt.paramInfos, widenGiven(mt.resultType, alt))
                case (pt: PolyType):
                    pt.derivedLambdaType(pt.paramNames, pt.paramInfos, widenGiven(pt.resultType, alt))
                case rt: if alt.symbol.isCoDefinedGiven(rt.typeSymbol): tp.widenToParents else: tp

            def widenPrefix(alt: TermRef): Type =
                match alt.prefix.widen:
                case (pre: (TypeRef | ThisType)) if pre.typeSymbol.`is`(Module):
                    ps = pre.parents
                    if ps.isEmpty:
                        # The parents of a module class are non-empty, unless the module is a package.
                        assert(pre.typeSymbol.`is`(Package), pre)
                        pre
                    else: ps.reduceLeft(TypeComparer.andType(_, _))
                case wpre: wpre

            def comparePrefixes =
                """ If two alternatives have the same symbol, we pick the one with the most
                    specific prefix. To determine that, we widen the prefix types and also
                    widen module classes to the intersection of their parent classes. Then
                    if one of the resulting types is a more specific value type than the other,
                    it wins. Example:

                       trait A { given M = ... }
                       trait B extends A
                       object a extends A
                       object b extends B

                    In this case `b.M` would be regarded as more specific than `a.M`.
                """
                pre1 = widenPrefix(alt1)
                pre2 = widenPrefix(alt2)
                winsPrefix1 = isCompatible(pre1, pre2)
                winsPrefix2 = isCompatible(pre2, pre1)
                if winsPrefix1 == winsPrefix2: 0
                else if winsPrefix1: 1
                else: -1

            def compareWithTypes(tp1: Type, tp2: Type) =
                ownerScore = compareOwner(alt1.symbol.maybeOwner, alt2.symbol.maybeOwner)
                winsType1 = isAsGood(alt1, tp1, alt2, tp2)
                winsType2 = isAsGood(alt2, tp2, alt1, tp1)
                overload.println(i"compare({alt1}, {alt2})? {tp1} {tp2} {ownerScore} {winsType1} {winsType2}")
                if winsType1 and winsType2 and alt1.widenExpr.isStable and (alt1.widenExpr `frozen_=:=` alt2.widenExpr):
                    # alternatives are the same after following ExprTypes, pick one of them
                    # (prefer the one that is not a method, but that's arbitrary).
                    if alt1.widenExpr =:= alt2: -1 else: 1
                else:
                    # For new implicit resolution, take ownerscore as more significant than type resolution
                    # Reason: People use owner hierarchies to explicitly prioritize, we should not
                    # break that by changing implicit priority of types.
                    def drawOrOwner = if scheme == CompareScheme.New: ownerScore else: 0
                    match ownerScore:
                    case 1: if winsType1 or not winsType2: 1 else: drawOrOwner
                    case -1: if winsType2 or not winsType1: -1 else: drawOrOwner
                    case 0:
                        if winsType1 != winsType2: if winsType1: 1 else: -1
                        else if alt1.symbol == alt2.symbol: comparePrefixes
                        else: 0
            end compareWithTypes

            if alt1.symbol.`is`(PhantomSymbol) and not alt2.symbol.`is`(PhantomSymbol): -1
            else if alt2.symbol.`is`(PhantomSymbol) and not alt1.symbol.`is`(PhantomSymbol): 1
            else:
                fullType1 = widenGiven(alt1.widen, alt1)
                fullType2 = widenGiven(alt2.widen, alt2)
                strippedType1 = stripImplicit(fullType1)
                strippedType2 = stripImplicit(fullType2)
                result = compareWithTypes(strippedType1, strippedType2)
                if (result != 0): result  # no implicits either side: its' a draw  # prefer 1st alternative with no implicits  # prefer 2nd alternative with no implicits
                else if (strippedType1 `eq` fullType1): if (strippedType2 `eq` fullType2): 0 else: 1
                else if (strippedType2 `eq` fullType2): -1
                else: compareWithTypes(fullType1, fullType2)
                # continue by comparing implicits parameters
    end compare

    open def narrowMostSpecific(alts: List[TermRef])(using Context): List[TermRef] =
        record("narrowMostSpecific")
        match alts:
        case Nil: alts
        case _ :: Nil: alts
        case alt1 :: alt2 :: Nil:
            match compare(alt1, alt2):
            case 1: alt1 :: Nil
            case -1: alt2 :: Nil
            case 0: alts
        case alt :: alts1:
            def survivors(previous: List[TermRef], alts: List[TermRef]): List[TermRef] =
                match alts:
                case alt :: alts1:
                    match compare(previous.head, alt):
                    case 1: survivors(previous, alts1)
                    case -1: survivors(alt :: previous.tail, alts1)
                    case 0: survivors(alt :: previous, alts1)
                case Nil: previous

            val best :: rest = (survivors(alt :: Nil, alts1): @unchecked)

            def asGood(alts: List[TermRef]): List[TermRef] =
                match alts:
                case alt :: alts1: if (compare(alt, best) < 0): asGood(alts1) else: alt :: asGood(alts1)
                case nil: Nil

            best :: asGood(rest)

    open def resolveOverloaded(alts: List[TermRef], pt: Type)(using Context): List[TermRef] =
        """ Resolve overloaded alternative `alts`, given expected type `pt`.
            Two trials: First, without implicits or SAM conversions enabled. Then,
            if the first finds no eligible candidates, with implicits and SAM conversions enabled.
        """
        record("resolveOverloaded")

        def resultConforms(altSym: Symbol, altType: Type, resultType: Type)(using Context): Boolean =
            """ Is `alt` a method or polytype whose result type after the first value parameter
                section conforms to the expected type `resultType`? If `resultType`
                is a `IgnoredProto`, pick the underlying type instead.
            """
            match resultType.revealIgnored:
            case (resultType: ValueType):
                match altType.widen:
                case (tp: PolyType): resultConforms(altSym, instantiateWithTypeVars(tp), resultType)
                case (tp: MethodType): constrainResult(altSym, tp.resultType, resultType)
                case _: True
            case _: True

        def adaptByResult(chosen: TermRef, alts: List[TermRef]) =
            """ If the `chosen` alternative has a result type incompatible with the expected result
                type `pt`, run overloading resolution again on all alternatives that do match `pt`.
                If the latter succeeds with a single alternative, return it, otherwise
                fallback to `chosen`.

                Note this order of events is done for speed. One might be tempted to
                preselect alternatives by result type. But this is slower, because it discriminates
                less. The idea is when searching for a best solution, as is the case in overloading
                resolution, we should first try criteria which are cheap and which have a high
                probability of pruning the search. result type comparisons are neither cheap nor
                do they prune much, on average.
            """
            match pt:
            case (pt: FunProto) if not explore(resultConforms(chosen.symbol, chosen, pt.resultType)):
                conformingAlts =
                    alts.filterConserve: alt =>
                        (alt `ne` chosen) and explore(resultConforms(alt.symbol, alt, pt.resultType))

                match conformingAlts:
                case Nil: chosen
                case alt2 :: Nil: alt2
                case alts2:
                    match resolveOverloaded(alts2, pt):
                    case alt2 :: Nil: alt2
                    case _: chosen
            case _: chosen

        def resolve(alts: List[TermRef]): List[TermRef] =
            match pt:
            case (pt: FunProto):
                if pt.applyKind == ApplyKind.Using:
                    alts0 = alts.filterConserve(_.widen.stripPoly.isImplicitMethod)
                    if alts0 `ne` alts: return resolve(alts0)
                else if alts.exists(_.widen.stripPoly.isContextualMethod):
                    return resolveMapped(alts, alt => stripImplicit(alt.widen), pt)
            case _: ()
            var found := withoutMode(Mode.ImplicitsEnabled)(resolveOverloaded1(alts, pt))
            if found.isEmpty and ctx.mode.`is`(Mode.ImplicitsEnabled): found := resolveOverloaded1(alts, pt)
            match found:
            case alt :: Nil: adaptByResult(alt, alts) :: Nil
            case _: found
        end resolve

        val tryApply: Type => Boolean =
            """ Try an apply method, if
                 - the result is applied to value arguments and alternative is not a method, or
                 - the result is applied to type arguments and alternative is not polymorphic
            """
            alt =>
                match pt:
                case (pt: FunProto): not alt.widen.stripPoly.isInstanceOf[MethodType]
                case (pt: PolyProto): not alt.widen.isInstanceOf[PolyType]
                case _: False

        def applyMembers(alt: TermRef): List[TermRef] =
            """ Replace each alternative by its apply members where necessary.
                If an apply member is itself a polymorphic function `[T] => F` where `F` is
                a function type, as is the case for the `apply` of a polymorphic function value,
                expand it further to the apply members of `F`, mirroring the repeated apply
                insertion done in `Typer.tryInsertApplyOrImplicit`.
            """
            if (tryApply(alt)):
                qual =
                    match alt.widen:
                    case (pt: PolyType): wildApprox(pt.resultType)
                    case _: alt

                qual.member(nme.apply).alternatives.map(TermRef(alt, nme.apply, _)).flatMap: applyAlt =>
                    match applyAlt.widen:
                    case (pt: PolyType) if defn.isFunctionType(pt.resultType): applyMembers(applyAlt)
                    case _: applyAlt :: Nil
            else: alt :: Nil

        def retract(alt: TermRef): TermRef =
            """ Fall back from an apply method, or a chain of apply methods,
                to its original alternative
            """
            if (alt.name == nme.apply and not alts.contains(alt)):
                match alts.find(_.symbol == alt.prefix.termSymbol):
                case Some(orig): orig
                case `None`:
                    match alt.prefix:
                    case (pre: TermRef) if pre.name == nme.apply: retract(pre)
                    case _: alt
            else: alt

        if (alts.exists(tryApply)):
            expanded = alts.flatMap(applyMembers)
            resolve(expanded).map(retract)
        else: resolve(alts)
    end resolveOverloaded

    private def resolveOverloaded1(alts: List[TermRef], pt: Type)(using Context): List[TermRef] =
        """ This private version of `resolveOverloaded` does the bulk of the work of
            overloading resolution, but does neither result adaptation nor apply insertion.
            It might be called twice from the public `resolveOverloaded` method, once with
            implicits and SAM conversions enabled, and once without.
        """
        trace(i"resolve over {alts}%, %, pt = {pt}", typr, show = True):
            record(s"resolveOverloaded1", alts.length)
            def isDetermined(alts: List[TermRef]) = alts.isEmpty or alts.tail.isEmpty

            def typeShape(tree: untpd.Tree): Type =
                """ The shape of given tree as a type; cannot handle named arguments."""
                match tree:
                case untpd.Function(args, body):
                    defn.FunctionNOf(
                        args.map(Function.const(defn.AnyType)),
                        typeShape(body),
                        isContextual = untpd.isContextualClosure(tree)
                    )
                case Match(EmptyTree, _):
                    defn.PartialFunctionClass.typeRef.appliedTo(defn.AnyType :: defn.NothingType :: Nil)
                case _: defn.NothingType

            def treeShape(tree: untpd.Tree): Tree =
                """ The shape of given tree as a type; is more expensive than
                    typeShape but can can handle named arguments.
                """
                match tree:
                case NamedArg(name, arg):
                    argShape = treeShape(arg)
                    cpy.NamedArg(tree)(name, argShape).withType(argShape.tpe)
                case _: dummyTreeOfType(typeShape(tree))

            def narrowByTypes(alts: List[TermRef], argTypes: List[Type], resultType: Type): List[TermRef] =
                alts.filterConserve(isApplicableMethodRef(_, argTypes, resultType, ArgMatch.CompatibleCAP))

            def normArg(alts: List[TermRef], arg: untpd.Tree, idx: Int): untpd.Tree =
                """ Normalization steps before checking arguments:

                                   { expr }   -->   expr
                      (x1, ..., xn) => expr   -->   ((x1, ..., xn)) => expr
                         if n != 1, no alternative has a corresponding formal parameter that
                         is an n-ary function, and at least one alternative has a corresponding
                         formal parameter that is a unary function.
                """
                match arg:
                case Block(Nil, expr) if not expr.isEmpty: normArg(alts, expr, idx)
                case untpd.Function(args: List[untpd.ValDef] @unchecked, body):
                    # If ref refers to a method whose parameter at index `idx` is a function type,
                    # the parameters of that function, otherwise Nil.
                    # We return Nil for both nilary functions and non-functions,
                    # because we won't be making tupled functions for nilary functions anyways,
                    # seeing as there is no Tuple0.
                    def params(ref: TermRef) =
                        formals = ref.widen.firstParamTypes
                        if formals.length > idx:
                            match formals(idx).dealias:
                            case defn.FunctionNOf(args, _, _): args
                            case _: Nil
                        else: Nil

                    def isCorrectUnaryFunction(alt: TermRef): Boolean =
                        formals = params(alt)
                        formals.length == 1 and:
                            match formals.head:
                            case (formal: TypeParamRef):
                                # While `formal` isn't a tuple type of the correct arity,
                                # it's a type parameter (a method type parameter presumably)
                                # so check its bounds allow for a tuple type of the correct arity.
                                # See i21682 for an example.
                                tup = defn.tupleType(args.map(v => if v.tpt.isEmpty: WildcardType else: typedAheadType(v.tpt).tpe))
                                val TypeBounds(lo, hi) = formal.paramInfo
                                lo <:< tup and tup <:< hi
                            case formal: ptIsCorrectProduct(formal, args)

                    numArgs = args.length
                    # `isGenericTuple = true` is the safe choice here. It means the i'th tuple
                    # element is selected with `(i)` instead of `_i`, which gives the same code
                    # in the end, but the compilation time and the ascribed type are more involved.
                    # It also means that -Ytest-pickler -Xprint-types fails for sources exercising
                    # the idiom since after pickling the target is known, so _i is used directly.
                    if numArgs > 1 and not alts.exists(params(_).lengthIs == numArgs) and alts.exists(isCorrectUnaryFunction):
                        desugar.makeTupledFunction(args, body, isGenericTuple = True)
                    else: arg
                case _: arg
            end normArg

            candidates =
                match pt:
                case FunProto(args, resultType) as pt:
                    numArgs = args.length

                    def sizeFits(alt: TermRef): Boolean =
                        match alt.widen.stripPoly:
                        case (tp: MethodType):
                            ptypes = tp.paramInfos
                            numParams = ptypes.length
                            def isVarArgs = ptypes.nonEmpty and ptypes.last.isRepeatedParam

                            def numDefaultParams =
                                if alt.symbol.hasDefaultParams:
                                    fn = ref(alt, needLoad = False)
                                    ptypes.indices.count(n => not findDefaultGetter(fn, n, testOnly = True).isEmpty)
                                else: 0

                            if numParams < numArgs: isVarArgs
                            else if numParams == numArgs: True
                            else:
                                numNecessaryArgs = numParams - numDefaultParams
                                if numNecessaryArgs <= numArgs: True
                                else if numNecessaryArgs == numArgs + 1: isVarArgs
                                else: False
                        case _: numArgs == 0

                    def narrowBySize(alts: List[TermRef]): List[TermRef] = alts.filterConserve(sizeFits(_))

                    def narrowByShapes(alts: List[TermRef]): List[TermRef] =
                        if args.exists(untpd.isFunctionWithUnknownParamType):
                            normArgs = args.mapWithIndexConserve(normArg(alts, _, _))
                            if hasNamedArg(args): narrowByTrees(alts, normArgs.map(treeShape), resultType)
                            else: narrowByTypes(alts, normArgs.map(typeShape), resultType)
                        else: alts

                    def narrowByTrees(alts: List[TermRef], args: List[Tree], resultType: Type): List[TermRef] =
                        alts.filterConserve: alt =>
                            isApplicableMethodRef(alt, args, resultType, keepConstraint = False, ArgMatch.CompatibleCAP)

                    record("resolveOverloaded.FunProto", alts.length)
                    alts1 = narrowBySize(alts)
                    overload.println(i"narrowed by size: {alts1.map(_.symbol.showDcl)}%, %")
                    if isDetermined(alts1): alts1
                    else:
                        record("resolveOverloaded.narrowedBySize", alts1.length)
                        alts2 = narrowByShapes(alts1)
                        overload.println(i"narrowed by shape: {alts2.map(_.symbol.showDcl)}%, %")
                        if isDetermined(alts2): alts2
                        else:
                            record("resolveOverloaded.narrowedByShape", alts2.length)
                            pretypeArgs(alts2, pt)
                            narrowByTrees(alts2, pt.typedArgs(normArg(alts2, _, _)), resultType)
                case PolyProto(targs1, pt1) as pt:
                    alts1 = alts.filterConserve(pt.canInstantiate)
                    if isDetermined(alts1): alts1
                    else:
                        def withinBounds(alt: TermRef) =
                            match alt.widen:
                            case (tp: PolyType):
                                TypeOps.boundsViolations(targs1, tp.paramInfos, _.substParams(tp, _), NoType).isEmpty

                        alts2 = alts1.filter(withinBounds)
                        if isDetermined(alts2): alts2 else: resolveMapped(alts1, _.widen.appliedTo(targs1.tpes), pt1)
                case pt:
                    compat = alts.filterConserve(normalizedCompatible(_, pt, keepConstraint = False))
                    if compat.isEmpty:
                        match pt:
                        case SAMType(mtp, _):
                            # If we have a SAM type as expected type, treat it as if the expression was eta-expanded
                            # Note 1: No need to do that for function types, the previous normalizedCompatible test already
                            # handles those.
                            # Note 2: This case should not be moved to the enclosing match
                            # since fSAM types must be considered only if there are no candidates.
                            # For example, the second f should be chosen for the following code:
                            #    def f(x: String): Unit = ???
                            #    def f: java.io.OutputStream = ???
                            #    new java.io.ObjectOutputStream(f)
                            narrowByTypes(alts, mtp.paramInfos, mtp.resultType)
                        case _:
                            # pick any alternatives that are not methods since these might be convertible
                            # to the expected type, or be used as extension method arguments.
                            convertible =
                                alts.filterNot(alt => normalize(alt, IgnoredProto(pt)).widenSingleton.isInstanceOf[MethodType])

                            if convertible.length == 1: convertible else: compat
                    else: compat

            def skipParamClause(argTypes: List[Type], typeArgs: List[Type])(alt: TermRef): Type =
                """ The type of alternative `alt` after instantiating its first parameter
                    clause with `argTypes`. In addition, if the resulting type is a PolyType
                    and `typeArgs` matches its parameter list, instantiate the result with `typeArgs`.
                """
                def skip(tp: Type): Type =
                    match tp:
                    case (tp: PolyType):
                        match skip(tp.resultType):
                        case NoType: NoType
                        case (rt: PolyType) if typeArgs.length == rt.paramInfos.length:
                            tp.derivedLambdaType(resType = rt.instantiate(typeArgs))
                        case rt: tp.derivedLambdaType(resType = rt).asInstanceOf[PolyType].flatten
                    case (tp: MethodType): tp.instantiate(argTypes)
                    case _: NoType

                skip(alt.widen)

            def resultIsMethod(tp: Type): Boolean =
                match tp.widen.stripPoly:
                case (tp: MethodType): stripInferrable(tp.resultType).isInstanceOf[MethodType]
                case _: False

            record("resolveOverloaded.narrowedApplicable", candidates.length)
            if pt.unusableForInference:
                # `pt` might have become erroneous by typing arguments of FunProtos.
                # If `pt` is erroneous, don't try to go further; report the error in `pt` instead.
                candidates
            else:
                found = narrowMostSpecific(candidates)
                if found.length <= 1: found
                else:
                    deepPt = pt.deepenProto
                    match deepPt:
                    case FunProto(_, PolyProto(targs, resType)) as pt:
                        # try to narrow further with snd argument list and following type params
                        pretypeArgs(candidates, pt)
                        resolveMapped(candidates, skipParamClause(pt.typedArgs().tpes, targs.tpes), resType)
                    case FunProto(_, resType: FunOrPolyProto) as pt:
                        # try to narrow further with snd argument list
                        pretypeArgs(candidates, pt)
                        resolveMapped(candidates, skipParamClause(pt.typedArgs().tpes, Nil), resType)
                    case _:
                        # prefer alternatives that need no eta expansion
                        noCurried = alts.filterConserve(not resultIsMethod(_))
                        noCurriedCount = noCurried.length
                        if noCurriedCount == 1: noCurried
                        else if noCurriedCount > 1 and noCurriedCount < alts.length: resolveOverloaded1(noCurried, pt)
                        else:
                            # prefer alternatves that match without default parameters
                            noDefaults = alts.filterConserve(not _.symbol.hasDefaultParams)
                            noDefaultsCount = noDefaults.length
                            if noDefaultsCount == 1: noDefaults
                            else if noDefaultsCount > 1 and noDefaultsCount < alts.length: resolveOverloaded1(noDefaults, pt)
                            else if deepPt `ne` pt:
                                # try again with a deeper known expected type
                                resolveOverloaded1(alts, deepPt)
                            else: candidates
    end resolveOverloaded1

    open def ptIsCorrectProduct(formal: Type, params: List[untpd.ValDef])(using Context): Boolean =
        """ Is `formal` a product type which is elementwise compatible with `params`?"""
        isFullyDefined(formal, ForceDegree.flipBottom) and (defn.isProductSubType(formal) or formal.isNamedTupleType)
        and tupleComponentTypes(formal).corresponds(params)((argType, param) => param.tpt.isEmpty or argType.widenExpr <:< typedAheadType(param.tpt).tpe)

    open def trimParamss(t: Type, paramss: List[List[Symbol]])(using Context): (List[List[Symbol]], Int) =
        """ The largest suffix of `paramss` that has the same first parameter name as `t`,
            plus the number of term parameters in `paramss` that come before that suffix.
        """
        match t:
        case MethodType(Nil): trimParamss(t.resultType, paramss)
        case (t: MethodOrPoly):
            firstParamName = t.paramNames.head

            def recur(pss: List[List[Symbol]], skipped: Int): (List[List[Symbol]], Int) =
                match (pss: @unchecked):
                case ((p :: _) as ps) :: pss1:
                    if p.name == firstParamName: (pss, skipped)
                    else: recur(pss1, if p.name.isTermName: skipped + ps.length else: skipped)
                case Nil: (pss, skipped)

            recur(paramss, 0)
        case _: (Nil, 0)

    open def resolveMapped(alts: List[TermRef], f: TermRef => Type, pt: Type)(using Context): List[TermRef] =
        """ Resolve overloading by mapping to a different problem where each alternative's
            type is mapped with `f`, alternatives with non-existing types or symbols are dropped, and the
            expected type is `pt`. Map the results back to the original alternatives.
        """
        reverseMapping =
            alts.flatMap: alt =>
                t = f(alt)
                if t.exists and alt.symbol.exists:
                    val (trimmed, skipped) = trimParamss(t.stripPoly, alt.symbol.rawParamss)
                    mappedSym = alt.symbol.asTerm.copy(info = t)
                    mappedSym.rawParamss := trimmed
                    val (pre, totalSkipped) =
                        match mappedAltInfo(alt.symbol):
                        case Some((pre, prevSkipped)):
                            mappedSym.removeAnnotation(defn.MappedAlternativeAnnot)
                            (pre, skipped + prevSkipped)
                        case `None`: (alt.prefix, skipped)
                    mappedSym.addAnnotation:
                        Annotation:
                            TypeTree(defn.MappedAlternativeAnnot.typeRef.appliedTo(pre, ConstantType(Constant(totalSkipped))))
                    Some((TermRef(NoPrefix, mappedSym), alt))
                else: `None`

        mapped = reverseMapping.map(_._1)
        overload.println(i"resolve mapped: {mapped.map(_.widen)}%, % with {pt}")
        resolveOverloaded(mapped, pt)(using ctx.retractMode(Mode.SynthesizeExtMethodReceiver)).map:
            reverseMapping.toMap

    private def pretypeArgs(alts: List[TermRef], pt: FunProto)(using Context): Unit =
        """ Try to typecheck any arguments in `pt` that are function values missing a
            parameter type. If the formal parameter types corresponding to a closure argument
            all agree on their argument types, typecheck the argument with an expected
            function or partial function type that contains these argument types,
            The result of the typecheck is stored in `pt`, to be retrieved when its `typedArgs` are selected.
            The benefit of doing this is to allow idioms like this:

               def map(f: Char => Char): String = ???
               def map[U](f: Char => U): Seq[U] = ???
               map(x => x.toUpper)

            Without `pretypeArgs` we'd get a "missing parameter type" error for `x`.
            With `pretypeArgs`, we use the `Char => ?` as the expected type of the
            closure `x => x.toUpper`, which makes the code typecheck.
        """
        def recur(altFormals: List[List[Type]], args: List[untpd.Tree]): Unit =
            match args:
            case arg :: args1 if not altFormals.exists(_.isEmpty):
                def isUniform[T](xs: List[T])(p: (T, T) => Boolean) = xs.forall(p(_, xs.head))
                val formalsForArg: List[Type] = altFormals.map(_.head)

                def argTypesOfFormal(formal: Type): List[Type] =
                    match formal.dealias:
                    case defn.FunctionOf(args, result, isImplicit): args
                    case defn.PartialFunctionOf(arg, result): arg :: Nil
                    case _: Nil

                val formalParamTypessForArg: List[List[Type]] = formalsForArg.map(argTypesOfFormal)
                if (formalParamTypessForArg.forall(_.nonEmpty) and isUniform(formalParamTypessForArg)((x, y) => x.length == y.length)):
                    # Given definitions above, for i = 1,...,m,
                    #   ps(i) = List(p_i_1, ..., p_i_n)  -- i.e. a column
                    # If all p_i_k's are the same, assume the type as formal parameter
                    # type of the i'th parameter of the closure.
                    commonParamTypes =
                        formalParamTypessForArg.transpose.map: ps =>
                            if (isUniform(ps)(_ `frozen_=:=` _)): ps.head else: WildcardType

                    def isPartial =
                        """ Should we generate a partial function for the arg ?"""
                        match untpd.functionWithUnknownParamType(arg):
                        case Some(_: untpd.Match): formalsForArg.exists(_.isRef(defn.PartialFunctionClass))
                        case _: False

                    commonFormal =
                        if (isPartial): defn.PartialFunctionOf(commonParamTypes.head, WildcardType)
                        else:
                            defn.FunctionNOf(commonParamTypes, WildcardType, isContextual = untpd.isContextualClosure(arg))

                    overload.println(i"pretype arg {arg} with expected type {commonFormal}")
                    # We can cache the adapted argument here because the expected type
                    # is a common type shared by all overloading candidates.
                    if (commonParamTypes.forall(isFullyDefined(_, ForceDegree.flipBottom))):
                        withMode(Mode.ImplicitsEnabled)(pt.cacheArg(arg, pt.typedArg(arg, commonFormal)))
                recur(altFormals.map(_.tail), args1)
            case _: ()

        recur(alts.map(_.widen.firstParamTypes), pt.args)

    private def harmonizeWith[T <: AnyRef](ts: List[T])(tpe: T => Type, adapt: (T, Type) => T)(using Context): List[T] =
        def targetClass(ts: List[T], cls: Symbol, intLitSeen: Boolean): Symbol =
            match ts:
            case t :: ts1:
                match tpe(t).widenTermRefExpr:
                case ConstantType(c: Constant) if c.tag == IntTag: targetClass(ts1, cls, True)
                case t:
                    sym = if t.isRepeatedParam: t.argTypesLo.head.classSymbol else: t.classSymbol
                    if (not sym.isNumericValueClass or cls.exists and cls != sym): NoSymbol
                    else: targetClass(ts1, sym, intLitSeen)
            case Nil: if (cls != defn.IntClass and intLitSeen): cls else: NoSymbol

        cls = targetClass(ts, NoSymbol, False)
        if (cls.exists):
            def lossOfPrecision(n: Int): Boolean = cls == defn.FloatClass and n.toFloat.toInt != n
            var canAdapt := True

            ts1 =
                ts.mapConserve: t =>
                    match tpe(t).widenTermRefExpr:
                    case ConstantType(c: Constant) if c.tag == IntTag:
                        canAdapt &= c.convertTo(cls.typeRef) != None and not lossOfPrecision(c.intValue)
                        if (canAdapt): adapt(t, cls.typeRef) else: t
                    case _: t

            if (canAdapt): ts1 else: ts
        else: ts

    open def harmonize(trees: List[Tree])(using Context): List[Tree] =
        """ If `trees` all have numeric value types, and they do not have all the same type,
            pick a common numeric supertype and try to convert all constant Int literals to this type.
            If the resulting trees all have the same type, return them instead of the original ones.
        """
        def adaptDeep(tree: Tree, pt: Type): Tree =
            match tree:
            case (cdef: CaseDef): tpd.cpy.CaseDef(cdef)(body = adaptDeep(cdef.body, pt))
            case _: adapt(tree, pt)

        if (ctx.isAfterTyper): trees else: harmonizeWith(trees)(_.tpe, adaptDeep)

    open def harmonic[T](harmonize: List[T] => List[T], pt: Type)(op: => List[T])(using Context): List[T] =
        """ Apply a transformation `harmonize` on the results of operation `op`,
            unless the expected type `pt` is fully defined.
            If the result is different (wrt eq) from the original results of `op`,
            revert back to the constraint in force before computing `op`.
            This reset is needed because otherwise the original results might
            have added constraints to type parameters which are no longer
            implied after harmonization. No essential constraints are lost by this because
            the result of harmonization will be compared again with the expected type.
            Test cases where this matters are in neg/harmomize.scala and run/weak-conformance.scala.

            Note: this assumes that the internal typing of the arguments using `op` does
            not leave any constraints, so the only info that is reset is the relationship
            between the argument's types and the expected type. I am not sure this will
            always be the case. If that property does not hold, we risk forgetting constraints
            which could lead to unsoundness.
        """
        if (not isFullyDefined(pt, ForceDegree.none)):
            origConstraint = ctx.typerState.constraint
            origElems = op
            harmonizedElems = harmonize(origElems)
            if (harmonizedElems `ne` origElems): ctx.typerState.constraint := origConstraint
            harmonizedElems
        else: op

    private def harmonizeTypes(tpes: List[Type])(using Context): List[Type] =
        """ If all `types` are numeric value types, and they are not all the same type,
            pick a common numeric supertype and widen any constant types in `tpes` to it.
            If the resulting types are all the same, return them instead of the original ones.
        """
        harmonizeWith(tpes)(identity, (tp, pt) => pt)

    open def extMethodApply(methodRef: untpd.Tree, receiver: Tree, pt: Type)(using Context): Tree =
        """ The typed application

             <methodRef>(<receiver>)    or
             <methodRef>[<type-args>](<receiver>)

            where <type-args> comes from `pt` if it is a (possibly ignored) PolyProto.
        """
        def normalizePt(tree: untpd.Tree, currentPt: Type): (untpd.Tree, Type) =
            """ Integrate the type arguments (if any) from `currentPt` into `tree`, and produce
                an expected type that hides the appropriate amount of information through IgnoreProto.
            """
            match currentPt:
            # Always reveal expected arguments to guide inference (needed for i9509.scala)
            case IgnoredProto(ignored: FunOrPolyProto): normalizePt(tree, ignored)
            # Always hide expected member to allow for chained extensions (needed for i6900.scala)
            case (_: SelectionProto): (tree, IgnoredProto(currentPt))
            case _: (tree, currentPt)

        val (core, pt1) = normalizePt(methodRef, pt)
        withMode(Mode.SynthesizeExtMethodReceiver):
            typed(
                untpd.Apply(core, untpd.TypedSplice(receiver, isExtensionReceiver = True) :: Nil),
                pt1,
                ctx.typerState.ownedVars
            )

    open def tryApplyingExtensionMethod(methodRef: TermRef, receiver: Tree)(using Context): Option[Tree] =
        """ Assuming methodRef is a reference to an extension method defined e.g. as

            extension [T1, T2](using A)(using B, C)(receiver: R)(using D)
              def foo[T3](using E)(f: F): G = ???

            return the tree representing methodRef partially applied to the receiver
            and all the implicit parameters preceding it (A, B, C)
            with the type parameters of the extension (T1, T2) inferred.
            None is returned if the implicit search fails for any of the leading implicit parameters
            or if the receiver has a wrong type (note that in general the type of the receiver
            might depend on the exact types of the found instances of the proceeding implicits).
            No implicit search is tried for implicits following the receiver or for parameters of the def (D, E).
        """
        # Drop all parameters sections of an extension method following the receiver.
        # The return type after truncation is not important
        def truncateExtension(tp: Type)(using Context): Type =
            match tp:
            case (poly: PolyType):
                poly.newLikeThis(poly.paramNames, poly.paramInfos, truncateExtension(poly.resType))
            case (meth: MethodType) if meth.isContextualMethod:
                meth.newLikeThis(meth.paramNames, meth.paramInfos, truncateExtension(meth.resType))
            case (meth: MethodType): meth.newLikeThis(meth.paramNames, meth.paramInfos, defn.AnyType)

        def replaceCallee(inTree: Tree, replacement: Tree)(using Context): Tree =
            match inTree:
            case Apply(fun, args): Apply(replaceCallee(fun, replacement), args)
            case TypeApply(fun, args): TypeApply(replaceCallee(fun, replacement), args)
            case _: replacement

        methodRefTree = ref(methodRef, needLoad = False)
        truncatedSym = methodRef.symbol.asTerm.copy(info = truncateExtension(methodRef.info))
        truncatedRefTree = untpd.TypedSplice(ref(truncatedSym)).withSpan(receiver.span)
        newCtx = ctx.fresh.setNewScope

        appliedTree =
            inContext(newCtx):
                # Introducing an auxiliary symbol in a temporary scope.
                # Entering the symbol indirectly by `newCtx.enter`
                # could instead add the symbol to the enclosing class
                # which could break the REPL.
                newCtx.scope.openForMutations.enter(truncatedSym)
                newCtx.typer.extMethodApply(truncatedRefTree, receiver, WildcardType)

        if appliedTree.tpe.exists and not appliedTree.tpe.isError:
            Some(replaceCallee(appliedTree, methodRefTree))
        else: `None`

    open def isApplicableExtensionMethod(methodRef: TermRef, receiverType: Type)(using Context): Boolean =
        methodRef.symbol.`is`(ExtensionMethod) and not receiverType.isBottomType
        and tryApplyingExtensionMethod(methodRef, nullLiteral.asInstance(receiverType)).nonEmpty

    open def captureWildcardsCompat(tp: Type, pt: Type)(using Context): Type =
        captured = captureWildcards(tp)
        if (captured `ne` tp) and isCompatible(captured, pt): captured else: tp
