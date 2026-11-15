# package dotty.tools
# package dotc
# package typer
from core import *
from util.Spans import Span
from Contexts import *
from Types import *
from Flags import *
from Symbols import *
from Names import *
from StdNames import *
from Constants import *
from TypeErasure import erasure, escapeJavaArray, hasStableErasure
from Decorators import *
from ProtoTypes import *
from Inferencing import fullyDefinedType, isFullyDefined
from ast import untpd
from transform.SyntheticMembers import *
from util import Property
from ast.Trees import genericEmptyTree
from annotation import tailrec, constructorOnly
from ast import tpd
from ast.tpd import *
from Synthesizer import *
from sbt.ExtractDependencies import *
from xsbti.api.DependencyContext import *
from TypeComparer import fullLowerBound, fullUpperBound

class Synthesizer(typer: Typer)(using @constructorOnly c: Context):
    """ Synthesize terms for special classes"""
    type SpecialHandler = (Type, Span) => Context ?=> TreeWithErrors
    """ Handlers to synthesize implicits for special types"""

    private type SpecialHandlers = List[(ClassSymbol, SpecialHandler)]

    val synthesizedClassTag: SpecialHandler =
        (formal, span) =>
            def instArg(tp: Type): Type =
                match tp.dealias:
                case (tp: AndOrType) if tp.tp1 =:= tp.tp2:
                    # Special case to avoid instantiating `Int & S` to `Int & Nothing` in
                    # i16328.scala. The intersection comes from an earlier instantiation
                    # to an upper bound.
                    # The dual situation with unions is harder to trigger because lower
                    # bounds are usually widened during instantiation.
                    instArg(tp.tp1)
                case (tvar: TypeVar) if ctx.typerState.constraint.contains(tvar):
                    # If tvar has a lower or upper bound:
                    #   1. If the bound is not another type variable, use this as approximation.
                    #   2. Otherwise, if the type can be forced to be fully defined, use that type
                    #      as approximation.
                    #   3. Otherwise leave argument uninstantiated.
                    # The reason for (2) is that we observed complicated constraints in i23611.scala
                    # that get better types if a fully defined type is computed than if several type
                    # variables are approximated incrementally. This is a minimization of some ZIO code.
                    # So in order to keep backwards compatibility (where before we _only_ did 2) we
                    # add that special case.
                    def isGroundConstr(tp: Type): Boolean =
                        match tp.dealias:
                        case (tvar: TypeVar) if ctx.typerState.constraint.contains(tvar): False
                        case (pref: TypeParamRef) if ctx.typerState.constraint.contains(pref): False
                        case (tp: AndOrType): isGroundConstr(tp.tp1) and isGroundConstr(tp.tp2)
                        case _: True

                    instArg:
                        if tvar.hasLowerBound:
                            if isGroundConstr(fullLowerBound(tvar.origin)): tvar.instantiate(fromBelow = True)
                            else if isFullyDefined(tp, ForceDegree.all): tp
                            else: NoType
                        else if tvar.hasUpperBound:
                            if isGroundConstr(fullUpperBound(tvar.origin)): tvar.instantiate(fromBelow = False)
                            else if isFullyDefined(tp, ForceDegree.all): tp
                            else: NoType
                        else: NoType
                case _: tp

            val tag =
                match formal.argInfos:
                case arg :: Nil:
                    match instArg(arg):
                    case defn.ArrayOf(elemTp):
                        val etag = typer.inferImplicitArg(defn.ClassTagClass.typeRef.appliedTo(elemTp), span)
                        if etag.tpe.isError: EmptyTree else: etag.select(nme.wrap)
                    case tp if hasStableErasure(tp) and not tp.isBottomTypeAfterErasure:
                        val sym = tp.typeSymbol
                        val classTagModul = ref(defn.ClassTagModule)
                        if defn.SpecialClassTagClasses.contains(sym):
                            classTagModul.select(sym.name.toTermName).withSpan(span)
                        else:
                            val normalTupleType = tp.normalizedTupleType

                            val specializedType =
                                if tp.typeSymbol.denot.isSpecializedTrait: normalTupleType else: erasure(normalTupleType)

                            val ctype = escapeJavaArray(specializedType)
                            if ctype.exists:
                                classTagModul.select(nme.apply).appliedToType(tp).appliedTo(clsOf(ctype)).withSpan(span)
                            else: EmptyTree
                    case _: EmptyTree
                case _: EmptyTree

            (tag, Nil)
    end synthesizedClassTag

    val synthesizedTypeTest: SpecialHandler =
        (formal, span) =>
            match formal.argInfos:
            case arg1 :: arg2 :: Nil if not defn.isBottomClass(arg2.typeSymbol):
                val srcPos = ctx.source.atSpan(span)
                val tp1 = fullyDefinedType(arg1, "TypeTest argument", srcPos)
                val tp2 = fullyDefinedType(arg2, "TypeTest argument", srcPos).normalized
                val sym2 = tp2.typeSymbol
                if tp1 <:< tp2:
                    # optimization when we know the typetest will always succeed
                    withNoErrors(ref(defn.TypeTestModule_identity).appliedToType(tp2).withSpan(span))
                else if sym2 == defn.AnyValClass or sym2 == defn.AnyRefAlias or sym2 == defn.ObjectClass:
                    EmptyTreeNoError
                else:
                    # Generate SAM: (s: <tp1>) => if s.isInstanceOf[<tp2>] then Some(s.asInstanceOf[s.type & <tp2>]) else None
                    def body(args: List[Tree]): Tree =
                        val arg :: Nil = (args: @unchecked)
                        val t = arg.tpe & tp2
                        If(
                            arg.isInstance(tp2),
                            ref(defn.SomeClass.companionModule.termRef).select(nme.apply).appliedToType(t).appliedTo(arg.select(nme.asInstanceOf_).appliedToType(t)),
                            ref(defn.NoneModule)
                        )

                    val tpe =
                        MethodType(List(nme.s))(
                            _ => List(tp1),
                            mth => defn.OptionClass.typeRef.appliedTo(mth.newParamRef(0) & tp2)
                        )

                    val meth = newAnonFun(ctx.owner, tpe, coord = span)
                    val typeTestType = defn.TypeTestClass.typeRef.appliedTo(List(tp1, tp2))
                    withNoErrors:
                        Closure(meth, tss => body(tss.head).changeOwner(ctx.owner, meth), targetType = typeTestType).withSpan:
                            span
            case _: EmptyTreeNoError
    end synthesizedTypeTest

    val synthesizedTupleFunction: SpecialHandler =
        (formal, span) =>
            match formal:
            case AppliedType(_, fun :: tupled :: Nil as funArgs):
                def functionTypeEqual(baseFun: Type, actualArgs: List[Type], actualRet: Type, expected: Type) =
                    expected =:= defn.FunctionNOf(actualArgs, actualRet, defn.isContextFunctionType(baseFun))

                val arity: Int =
                    if defn.isFunctionNType(fun):
                        # TupledFunction[(...) => R, ?]
                        match fun.functionArgInfos:
                        case funArgs :+ funRet if functionTypeEqual(fun, defn.tupleType(funArgs) :: Nil, funRet, tupled):
                            # TupledFunction[(...funArgs...) => funRet, ?]
                            funArgs.size
                        case _: -1
                    else if defn.isFunctionNType(tupled):
                        # TupledFunction[?, (...) => R]
                        match tupled.functionArgInfos:
                        case tupledArgs :: funRet :: Nil:
                            match tupledArgs.tupleElementTypes:
                            case Some(funArgs) if functionTypeEqual(tupled, funArgs, funRet, fun):
                                # TupledFunction[?, ((...funArgs...)) => funRet]
                                funArgs.size
                            case _: -1
                        case _: -1
                    else:
                        # TupledFunction[?, ?]
                        -1

                if arity == -1: EmptyTreeNoError
                else if arity <= Definitions.MaxImplementedFunctionArity:
                    withNoErrors:
                        ref(defn.RuntimeTupleFunctionsModule).select(s"tupledFunction{arity}".toTermName).appliedToTypes:
                            funArgs
                else:
                    withNoErrors:
                        ref(defn.RuntimeTupleFunctionsModule).select("tupledFunctionXXL".toTermName).appliedToTypes(funArgs)
            case _: EmptyTreeNoError
    end synthesizedTupleFunction

    val synthesizedCanEqual: SpecialHandler =
        """ If `formal` is of the form CanEqual[T, U], try to synthesize an
            `CanEqual.canEqualAny[T, U]` as solution.
        """
        (formal, span) =>
            def hasEq(tp: Type)(using Context): Boolean =
                """ Is there an `CanEqual[T, T]` instance, assuming -strictEquality?"""
                val inst = typer.inferImplicitArg(defn.CanEqualClass.typeRef.appliedTo(tp, tp), span)
                not inst.isEmpty and not inst.tpe.isError

            def validEqAnyArgs(tp1: Type, tp2: Type)(using Context) =
                typer.assumedCanEqual(tp1, tp2) or withMode(Mode.StrictEquality)(not hasEq(tp1) and not hasEq(tp2))
            """ Can we assume the canEqualAny instance for `tp1`, `tp2`?
                This is the case if assumedCanEqual(tp1, tp2), or
                one of `tp1`, `tp2` has a reflexive `CanEqual` instance.
            """

            def canComparePredefinedClasses(cls1: ClassSymbol, cls2: ClassSymbol): Boolean =
                """ Is an `CanEqual[cls1, cls2]` instance assumed for predefined classes `cls1`, cls2`?"""
                def cmpWithBoxed(cls1: ClassSymbol, cls2: ClassSymbol) =
                    cls2 == defn.NothingClass or cls2 == defn.boxedClass(cls1)
                    or cls1.isNumericValueClass and cls2.derivesFrom(defn.BoxedNumberClass)

                if cls1.isPrimitiveValueClass:
                    if cls2.isPrimitiveValueClass: cls1 == cls2 or cls1.isNumericValueClass and cls2.isNumericValueClass
                    else: cmpWithBoxed(cls1, cls2)
                else if cls2.isPrimitiveValueClass: cmpWithBoxed(cls2, cls1)
                else if cls1 == defn.NullClass: cls1 == cls2 or cls2.derivesFrom(defn.ObjectClass)
                else if cls2 == defn.NullClass: cls1.derivesFrom(defn.ObjectClass)
                else: cls1 == defn.NothingClass or cls2 == defn.NothingClass
            end canComparePredefinedClasses

            def canComparePredefined(tp1: Type, tp2: Type) =
                """ Some simulated `CanEqual` instances for predefined types. It's more efficient
                    to do this directly instead of setting up a lot of `CanEqual` instances to
                    interpret.
                """
                tp1.classSymbols.exists: cls1 =>
                    tp2.classSymbols.exists(cls2 => canComparePredefinedClasses(cls1, cls2))

            match formal.argTypes:
            case (arg1 :: arg2 :: Nil) as args:
                List(arg1, arg2).foreach(fullyDefinedType(_, "eq argument", ctx.source.atSpan(span)))
                if canComparePredefined(arg1, arg2) or not Implicits.strictEquality and explore(validEqAnyArgs(arg1, arg2)):
                    withNoErrors(ref(defn.CanEqual_canEqualAny).appliedToTypes(args).withSpan(span))
                else: EmptyTreeNoError
            case _: EmptyTreeNoError
    end synthesizedCanEqual

    val synthesizedValueOf: SpecialHandler =
        """ Creates a tree that will produce a ValueOf instance for the requested type.
           An EmptyTreeNoError is returned if materialization fails.
        """
        (formal, span) =>
            def success(t: Tree) = New(defn.ValueOfClass.typeRef.appliedTo(t.tpe), t :: Nil).withSpan(span)
            match formal.argInfos:
            case arg :: Nil:
                match fullyDefinedType(arg, "ValueOf argument", ctx.source.atSpan(span)).normalized.dealias:
                case ConstantType(c: Constant): withNoErrors(success(Literal(c)))
                case (tp: TypeRef) if tp.isRef(defn.UnitClass): withNoErrors(success(Literal(Constant(()))))
                case (n: TermRef): withNoErrors(success(ref(n)))
                case (ts: ThisType): withNoErrors(success(This(ts.cls)))
                case tp: EmptyTreeNoError
            case _: EmptyTreeNoError
    end synthesizedValueOf

    val synthesizedSingleton: SpecialHandler =
        (formal, span) =>
            match formal:
            case PreciseConstrained(tp, True):
                if tp.isSingletonBounded(frozen = False):
                    withNoErrors(ref(defn.Caps_erasedValue).appliedToType(formal).withSpan(span))
                else: withErrors(i"{tp} is not a singleton")
            case _: EmptyTreeNoError

    val synthesizedPrecise: SpecialHandler =
        (formal, span) =>
            match formal:
            case PreciseConstrained(tp, False):
                withNoErrors(ref(defn.Caps_erasedValue).appliedToType(formal).withSpan(span))
            case _: EmptyTreeNoError

    private def anonymousMirror(monoType: Type, impl: MirrorImpl, span: Span)(using Context) =
        """ Create an anonymous class `new Object { type MirroredMonoType = ... }`
            and mark it with given attachment so that it is made into a mirror at PostTyper.
        """
        if ctx.isAfterTyper: ctx.compilationUnit.needsMirrorSupport := True
        val monoTypeDef = untpd.TypeDef(tpnme.MirroredMonoType, untpd.TypeTree(monoType))

        val newImpl =
            untpd.Template(constr = untpd.emptyConstructor, parents = untpd.TypeTree(defn.ObjectType) :: untpd.TypeTree(defn.JavaSerializableClass.typeRef) :: Nil, derived = Nil, _self_ = EmptyValDef, body = monoTypeDef :: Nil).withAttachment(
                ExtendsSumOrProductMirror,
                impl
            )

        typer.typed(untpd.New(newImpl).withSpan(span))

    private def mirrorCore(parentClass: ClassSymbol, monoType: Type, mirroredType: Type, label: Name)(using Context) =
        """ The mirror type

               <parent> {
                 MirroredMonoType = <monoType>
                 MirroredType = <mirroredType>
                 MirroredLabel = <label>
               }
        """
        parentClass.typeRef.refinedWith(tpnme.MirroredMonoType, TypeAlias(monoType)).refinedWith(tpnme.MirroredType, TypeAlias(mirroredType)).refinedWith(
            tpnme.MirroredLabel,
            TypeAlias(ConstantType(Constant(label.toString)))
        )

    private def companionPath(pre: Type, cls: Symbol, span: Span)(using Context) =
        """ A path referencing the companion of `cls` with prefix `pre`"""
        val ref = tpd.ref(TermRef(pre, cls.companionModule))
        assert(ref.symbol.`is`(Module) and (cls.`is`(ModuleClass) or ref.symbol.companionClass == cls))
        ref.withSpan(span)

    private def checkFormal(formal: Type)(using Context): Boolean =
        @tailrec def loop(tp: Type): Boolean =
            match tp:
            case RefinedType(parent, _, _: TypeBounds): loop(parent)
            case RefinedType(_, _, _): False
            case _: True

        loop(formal)

    private def checkRefinement(formal: Type, name: TypeName, expected: Type, span: Span)(using Context): Unit =
        val actual = formal.findMember(name, NoPrefix).info
        if actual.exists and not (actual.bounds.contains(expected)):
            report.error(em"{name} mismatch, expected: {expected}, found: {actual}.", ctx.source.atSpan(span))

    extension (formal: Type):
        private def constrained_&(op: Context ?=> Type)(using Context): Type =
            """ `tp := op; tp <:< formal; formal & tp`"""
            val tp = op
            tp <:< formal
            formal & tp

    private def mkMirroredMonoType(mirroredType: HKTypeLambda)(using Context): Type =
        val monoMap =
            new TypeMap:
                def apply(t: Type) =
                    match t:
                    case TypeParamRef(lambda, n) if lambda `eq` mirroredType: mirroredType.paramInfos(n)
                    case t: mapOver(t)

        monoMap(mirroredType.resultType)

    private[Synthesizer] enum MirrorSource:
        case ClassSymbol(pre: Type, cls: Symbol)
        case Singleton(src: Symbol, tref: TermRef)
        case GenericTuple(tps: List[Type])
        case NamedTuple(nameTypePairs: List[(TermName, Type)])

        #[infix]# def sameTuple(that: MirrorSource)(using Context): Boolean =
            """ Tests that both sides are tuples of the same arity"""
            def arity(msrc: MirrorSource): Int =
                match msrc:
                case GenericTuple(tps): tps.size
                case ClassSymbol(_, cls) if defn.isTupleClass(cls): cls.typeParams.size  # tested in tests/pos/i13859.scala
                case _: -1

            def equivalent(n: Int, m: Int) = n == m and n > 0
            equivalent(arity(self), arity(that))

        def isSub(that: MirrorSource)(using Context): Boolean =
            """ A comparison that chooses the most specific MirrorSource, this is guided by what is necessary for
               `Mirror.Product.fromProduct`. i.e. its result type should be compatible with the erasure of `mirroredType`.
            """
            match (self, that):
            case (Singleton(src, _), ClassSymbol(_, cls)): src.info.classSymbol.isSubClass(cls)
            case (ClassSymbol(_, cls1), ClassSymbol(_, cls2)): cls1.isSubClass(cls2)
            case (Singleton(src1, _), Singleton(src2, _)): src1 `eq` src2
            case (_: ClassSymbol, _: Singleton): False
            case _: self `sameTuple` that

        def show(using Context): String =
            match self:
            case ClassSymbol(_, cls): i"{cls}"
            case Singleton(src, _): i"{src}"
            case GenericTuple(tps):
                val arity = tps.size
                if arity <= Definitions.MaxTupleArity: s"class Tuple{arity}"
                else: s"trait Tuple {{ def size: {arity} }}"
            case NamedTuple(nameTypePairs):
                val (names, types) = nameTypePairs.unzip
                val namesStr = names.map(_.show).mkString("(\"", "\", \"", "\")")
                val typesStr = types.map(_.show).mkString("(", ", ", ")")
                s"NamedTuple.NamedTuple[{namesStr}, {typesStr}]"

    private[Synthesizer] object MirrorSource:
        def reduce(mirroredType: Type)(using Context): Either[String, MirrorSource] =
            """ Reduces a mirroredType to either its most specific ClassSymbol,
                or a TermRef to a singleton value. These are
                the base elements required to generate a mirror.
            """
            match mirroredType:
            case (tp: TypeRef):
                val sym = tp.symbol
                if sym.isClass:
                    #[ direct ref to a class, not an alias ]# if sym.isAllOf(Case | Module):
                        # correct widened module ref. Tested in tests/run/i15234.scala
                        val singleton = sym.sourceModule
                        Right(MirrorSource.Singleton(singleton, TermRef(tp.prefix, singleton)))
                    else: Right(MirrorSource.ClassSymbol(tp.prefix, sym))
                else: reduce(tp.superType)
            case (tp: TermRef):
                def reduceToEnumOrCaseObject(tp: Type)(using Context): Symbol =
                    """ Dealias a path type to extract the underlying definition when it is either
                        a singleton enum case or a case object.
                    """
                    match tp:
                    case (tp: TermRef):
                        val sym = tp.termSymbol
                        if sym.isEnumCase or (sym.isClass and sym.isAllOf(Case | Module)): sym
                        else if sym.exists and not tp.isOverloaded: reduceToEnumOrCaseObject(tp.underlying.widenExpr)
                        else: NoSymbol
                    case _: NoSymbol

                # capture enum singleton types. Tested in tests/run/i15234.scala
                val singleton = reduceToEnumOrCaseObject(tp)
                if singleton.exists: Right(MirrorSource.Singleton(singleton, tp)) else: reduce(tp.underlying)
            case (tp: HKTypeLambda) if tp.resultType.isInstanceOf[HKTypeLambda]:
                Left(i"its subpart `{tp}` is not a supported kind (either `*` or `* -> *`)")
            case (tp: TypeProxy):
                match tp:
                case AppliedType(tref: TypeRef, _) as tp if tref.symbol == defn.PairClass:
                    match tp.tupleElementTypes:
                    case Some(types):
                        # avoid type aliases for tuples
                        Right(MirrorSource.GenericTuple(types))
                    case _: reduce(tp.underlying)
                case defn.NamedTupleDirect(_, _):
                    Right(MirrorSource.NamedTuple(tp.namedTupleElementTypes(derived = False)))
                case (tp: MatchType):
                    val n = tp.tryNormalize
                    if n.exists: reduce(n) else: Left(i"its subpart `{tp}` is an unreducible match type.")
                case _: reduce(tp.superType)
            case AndType(l, r) as tp:
                [res
                for lsrc in reduce(l)
                for rsrc in reduce(r)
                for res in locally:
                    if lsrc.isSub(rsrc): Right(lsrc)
                    else if rsrc.isSub(lsrc): Right(rsrc)
                    else:
                        Left(i"its subpart `{tp}` is an intersection of unrelated definitions {lsrc.show} and {rsrc.show}.")
                ]
            case (tp: OrType): Left(i"its subpart `{tp}` is a top-level union type.")
            case tp: Left(i"its subpart `{tp}` is an unsupported type.")
    end MirrorSource

    private def productMirror(mirroredType: Type, formal: Type, span: Span)(using Context): TreeWithErrors =
        def newTupleMirror(arity: Int): Tree =
            New(defn.RuntimeTupleMirrorTypeRef, Literal(Constant(arity)) :: Nil)
        """ `new scala.runtime.TupleMirror(arity)`
            using TupleMirror avoids generating anonymous classes for tuple mirrors.
        """

        def makeNamedTupleProductMirror(nameTypePairs: List[(TermName, Type)]): TreeWithErrors =
            val (labels, typeElems) = nameTypePairs.unzip
            val elemLabels = labels.map(label => ConstantType(Constant(label.toString)))
            val mirrorRef: Type => Tree = _ => newTupleMirror(typeElems.size)
            makeProductMirror(typeElems, elemLabels, tpnme.NamedTuple, mirrorRef)
        end makeNamedTupleProductMirror

        def makeTupleProductMirror(tps: List[Type]): TreeWithErrors =
            val arity = tps.size
            if arity <= Definitions.MaxTupleArity:
                val tupleCls = defn.TupleType(arity).nn.classSymbol
                makeClassProductMirror(tupleCls.owner.reachableThisType, tupleCls, Some(tps))
            else:
                val elemLabels = ([ConstantType(Constant(s"_{i}")) for i in 1 `to` arity]).toList
                val mirrorRef: Type => Tree = _ => newTupleMirror(arity)
                makeProductMirror(tps, elemLabels, tpnme.Tuple, mirrorRef)
        end makeTupleProductMirror

        def makeClassProductMirror(pre: Type, cls: Symbol, tps: Option[List[Type]]) =
            val accessors = cls.caseAccessors
            val elemLabels = accessors.map(acc => ConstantType(Constant(acc.name.toString)))
            val typeElems = tps.getOrElse(accessors.map(mirroredType.resultType.memberInfo(_).widenExpr))

            val mirrorRef =
                (monoType: Type) =>
                    if cls.useCompanionAsProductMirror: companionPath(pre, cls, span)
                    else if defn.isTupleClass(cls): newTupleMirror(typeElems.size)
                    else: anonymousMirror(monoType, MirrorImpl.OfProduct(pre), span)

            makeProductMirror(typeElems, elemLabels, cls.name, mirrorRef)
        end makeClassProductMirror

        def makeProductMirror(typeElems: List[Type], elemLabels: List[Type], label: Name, mirrorRef: Type => Tree): TreeWithErrors =
            val nestedPairs = TypeOps.nestedPairs(typeElems)
            val (monoType, elemsType) =
                match mirroredType:
                case (mirroredType: HKTypeLambda):
                    (mkMirroredMonoType(mirroredType), mirroredType.derivedLambdaType(resType = nestedPairs))
                case _: (mirroredType, nestedPairs)
            val elemsLabels = TypeOps.nestedPairs(elemLabels)
            checkRefinement(formal, tpnme.MirroredElemTypes, elemsType, span)
            checkRefinement(formal, tpnme.MirroredElemLabels, elemsLabels, span)

            val mirrorType =
                formal.constrained_& :
                    mirrorCore(defn.Mirror_ProductClass, monoType, mirroredType, label).refinedWith(tpnme.MirroredElemTypes, TypeAlias(elemsType)).refinedWith(
                        tpnme.MirroredElemLabels,
                        TypeAlias(elemsLabels)
                    )

            withNoErrors(mirrorRef(monoType).cast(mirrorType).withSpan(span))
        end makeProductMirror

        match MirrorSource.reduce(mirroredType):
        case Right(msrc):
            match msrc:
            case MirrorSource.Singleton(_, tref):
                val singleton = tref.termSymbol  # prefer alias name over the original name
                val singletonPath = tpd.singleton(tref).withSpan(span)
                checkRefinement(formal, tpnme.MirroredElemTypes, defn.EmptyTupleModule.termRef, span)
                checkRefinement(formal, tpnme.MirroredElemLabels, defn.EmptyTupleModule.termRef, span)
                if tref.classSymbol.`is`(Scala2x):  # could be Scala 3 alias of Scala 2 case object.
                    val mirrorType =
                        formal.constrained_& :
                            mirrorCore(defn.Mirror_SingletonProxyClass, mirroredType, mirroredType, singleton.name)

                    val mirrorRef = New(defn.Mirror_SingletonProxyClass.typeRef, singletonPath :: Nil)
                    withNoErrors(mirrorRef.cast(mirrorType).withSpan(span))
                else:
                    val mirrorType =
                        formal.constrained_& :
                            mirrorCore(defn.Mirror_SingletonClass, mirroredType, mirroredType, singleton.name)

                    withNoErrors(singletonPath.cast(mirrorType).withSpan(span))
            case MirrorSource.GenericTuple(tps): makeTupleProductMirror(tps)
            case MirrorSource.NamedTuple(nameTypePairs): makeNamedTupleProductMirror(nameTypePairs)
            case MirrorSource.ClassSymbol(pre, cls):
                if cls.isGenericProduct:
                    if ctx.runZincPhases:
                        # The mirror should be resynthesized if the constructor of the
                        # case class `cls` changes. See `sbt-test/source-dependencies/mirror-product`.
                        val rec = ctx.compilationUnit.depRecorder
                        rec.addClassDependency(cls, DependencyByMemberRef)
                        rec.addUsedName(cls.primaryConstructor)
                    makeClassProductMirror(pre, cls, `None`)
                else: withErrors(i"{cls} is not a generic product because {cls.whyNotGenericProduct}")
        case Left(msg): withErrors(i"type `{mirroredType}` is not a generic product because {msg}")
    end productMirror

    private def sumMirror(mirroredType: Type, formal: Type, span: Span)(using Context): TreeWithErrors =
        val (acceptableMsg, pre, cls) =
            match MirrorSource.reduce(mirroredType):
            case Right(MirrorSource.Singleton(_, tp)):
                (i"its subpart `{tp}` is a term reference", NoType, NoSymbol)
            case Right(MirrorSource.ClassSymbol(pre, cls)): ("", pre, cls)
            case Right(MirrorSource.GenericTuple(tps)):
                val arity = tps.size

                val cls =
                    if arity <= Definitions.MaxTupleArity: defn.TupleType(arity).nn.classSymbol else: defn.PairClass

                ("", NoType, cls)
            case Right(MirrorSource.NamedTuple(_)): ("named tuples are not sealed classes", NoType, NoSymbol)
            case Left(msg): (msg, NoType, NoSymbol)
        val clsIsGenericSum = cls.isGenericSum(pre)
        if acceptableMsg.isEmpty and clsIsGenericSum:
            if ctx.runZincPhases:
                # The mirror should be resynthesized if any child of the sealed class
                # `cls` changes. See `sbt-test/source-dependencies/mirror-sum`.
                val rec = ctx.compilationUnit.depRecorder
                rec.addClassDependency(cls, DependencyByMemberRef)
                rec.addUsedName(cls, includeSealedChildren = True)
            val elemLabels = cls.children.map(c => ConstantType(Constant(c.name.toString)))

            def internalError(msg: => String)(using Context): Unit =
                report.error(
                    em"Internal error when synthesizing sum mirror for {cls}:\n                         |{msg}",
                    ctx.source.atSpan(span)
                )

            def childPrefix(child: Symbol)(using Context): Type =
                val symPre = TypeOps.childPrefix(pre, cls, child)
                if not symPre.exists: internalError(i"unable to refine child prefix for {child} from {pre}")
                symPre

            def refineAtPrefix(childPre: Type, child: Symbol, original: Type): Type =
                if childPre.exists: original.asSeenFrom(childPre, child.owner) else: original

            def solve(childPre: Type, child: Symbol): Type =
                match child:
                case (childClass: ClassSymbol):
                    assert(childClass.isOneOf(Case | Sealed))
                    if childClass.`is`(Module):
                        val module = childClass.sourceModule
                        refineAtPrefix(childPre, module, module.termRef)
                    else:
                        match refineAtPrefix(childPre, childClass, childClass.primaryConstructor.info):
                        case (info: PolyType):
                            # Compute the full child type by solving the subtype constraint
                            # `C[X1, ..., Xn] <: P`, where
                            #
                            #   - P is the current `mirroredType`
                            #   - C is the child class, with type parameters X1, ..., Xn
                            #
                            # Contravariant type parameters are minimized, all other type parameters are maximized.
                            def instantiate(using Context) =
                                val poly = constrained(info, untpd.EmptyTree)._1
                                val resType = poly.finalResultType

                                val target =
                                    match mirroredType:
                                    case (tp: HKTypeLambda): tp.resultType
                                    case tp: tp

                                resType <:< target
                                val tparams = poly.paramRefs
                                val variances = childClass.typeParams.map(_.paramVarianceSign)

                                @tailrec def fixInstances(cur: List[Type]): List[Type] =
                                    val next = cur.mapConserve(_.substParams(poly, cur))
                                    if next `eq` cur: next else: fixInstances(next)

                                val instanceTypes =
                                    val types0 =
                                        tparams.lazyZip(variances).map: (tparam, variance) =>
                                            TypeComparer.instanceType(tparam, fromBelow = variance < 0, Widen.Unions)

                                    fixInstances(types0)

                                val instanceType = resType.substParams(poly, instanceTypes)
                                # this is broken in tests/run/i13332intersection.scala,
                                # because type parameters are not correctly inferred.
                                instanceType
                            end instantiate

                            instantiate(using ctx.fresh.setExploreTyperState().setOwner(childClass))
                        case methTpe: methTpe.finalResultType
                case child: refineAtPrefix(childPre, child, child.termRef)
            end solve

            val (childPres, childTypes) =
                cls.children.map: c =>
                    val childPre = childPrefix(c)
                    (childPre, solve(childPre, c))
                .unzip
            val (monoType, elemsType) =
                match mirroredType:
                case (mirroredType: HKTypeLambda):
                    val elems = mirroredType.derivedLambdaType(resType = TypeOps.nestedPairs(childTypes))
                    (mkMirroredMonoType(mirroredType), elems)
                case _:
                    val elems = TypeOps.nestedPairs(childTypes)
                    (mirroredType, elems)

            val mirrorType =
                val labels = TypeOps.nestedPairs(elemLabels)
                formal.constrained_& :
                    mirrorCore(defn.Mirror_SumClass, monoType, mirroredType, cls.name).refinedWith(tpnme.MirroredElemTypes, TypeAlias(elemsType)).refinedWith(
                        tpnme.MirroredElemLabels,
                        TypeAlias(labels)
                    )

            val mirrorRef =
                if cls.useCompanionAsSumMirror: companionPath(pre, cls, span)
                else: anonymousMirror(monoType, MirrorImpl.OfSum(childPres), span)

            withNoErrors(mirrorRef.cast(mirrorType))
        else if acceptableMsg.nonEmpty:
            withErrors(i"type `{mirroredType}` is not a generic sum because {acceptableMsg}")
        else if not clsIsGenericSum:
            withErrors(i"{cls} is not a generic sum because {cls.whyNotGenericSum(pre)}")
        else: EmptyTreeNoError
    end sumMirror

    def makeMirror(synth: (Type, Type, Span) => Context ?=> TreeWithErrors, formal: Type, span: Span)(using Context): TreeWithErrors =
        if checkFormal(formal):
            match formal.member(tpnme.MirroredType).info:
            case TypeBounds(mirroredType, _):
                val defined = fullyDefinedType(mirroredType, "Mirror.*Of argument", ctx.source.atSpan(span))
                val stripped = TypeOps.stripTypeVars(defined)
                synth(stripped, formal, span)
            case other: EmptyTreeNoError
        else: EmptyTreeNoError

    val synthesizedProductMirror: SpecialHandler =
        (formal, span) => makeMirror(productMirror, formal, span)
    """ An implied instance for a type of the form `Mirror.Product { type MirroredType = T }`
        where `T` is a generic product type or a case object or an enum case.
    """

    val synthesizedSumMirror: SpecialHandler = (formal, span) => makeMirror(sumMirror, formal, span)
    """ An implied instance for a type of the form `Mirror.Sum { type MirroredType = T }`
        where `T` is a generic sum type.
    """

    val synthesizedMirror: SpecialHandler =
        (formal, span) => orElse(synthesizedProductMirror(formal, span), synthesizedSumMirror(formal, span))
    """ An implied instance for a type of the form `Mirror { type MirroredType = T }`
        where `T` is a generic sum or product or singleton type.
    """

    val synthesizedSpecialized: SpecialHandler =
        (formal, span) =>
            match formal:
            case AppliedType(tycon, arg :: Nil) if tycon =:= defn.SpecializedClass.typeRef:
                withNoErrors(TypeApply(ref(defn.SpecializedModule_apply), TypeTree(arg) :: Nil))
            case _: EmptyTreeNoError

    private def escapeJavaArray(tp: Type)(using Context): Type =
        match tp:
        case JavaArrayType(elemTp): defn.ArrayOf(escapeJavaArray(elemTp))
        case _: tp

    private enum ManifestKind:
        case Full, Opt, Clss

        def arrayElem = if self == Full: self else: Clss
        """ The kind that should be used for an array element, if we are `OptManifest` then this
            prevents wildcards arguments of Arrays being converted to `NoManifest`
        """
    end ManifestKind

    private def manifestFactoryOf(kind: ManifestKind): SpecialHandler =
        """ Manifest factory that does enough to satisfy the equality semantics for
            - `scala.reflect.OptManifest` (only runtime class is recorded)
            - `scala.reflect.Manifest` (runtime class of arguments are recorded, with wildcard upper bounds wrapped)
            however,`toString` may be different.

           There are some differences to `ClassTag`,
            e.g. in Scala 2 `manifest[Int @unchecked]` will fail, but `classTag[Int @unchecked]` succeeds.
        """
        (formal, span) =>
            from ManifestKind import *

            #[ Creates a tree that calls the factory method called constructor in object scala.reflect.Manifest ]#
            def factoryManifest(constructor: TermName, tparg: Type, args: *Tree): Tree =
                if args.contains(EmptyTree): EmptyTree
                else:
                    val factory = if kind == Full: defn.ManifestFactoryModule else: defn.ClassManifestFactoryModule
                    applyOverloaded(ref(factory), constructor, args.toList, tparg :: Nil, Types.WildcardType).withSpan:
                        span

            #[ Creates a tree representing one of the singleton manifests.]#
            def singletonManifest(name: TermName) =
                ref(defn.ManifestFactoryModule).select(name).ensureApplied.withSpan(span)

            def synthArrayManifest(elemTp: Type, kind: ManifestKind, topLevel: Boolean): Tree =
                factoryManifest(nme.arrayType, elemTp, synthesize(elemTp, kind.arrayElem, topLevel))

            def synthWildcardManifest(tp: Manifestable, hi: Type, topLevel: Boolean): Tree =
                """ manifests generated from wildcards can not equal Int,Long,Any,AnyRef,AnyVal etc,
                    so we wrap their upper bound.
                """
                factoryManifest(
                    nme.wildcardType,
                    tp,
                    singletonManifest(nme.Nothing),
                    synthesize(hi, Full, topLevel)
                )

            def synthArgManifests(tp: Manifestable): List[Tree] =
                """ `Nil` if not full manifest"""
                match tp:
                case AppliedType(_, args) if kind == Full and tp.typeSymbol.isClass:
                    args.map(synthesize(_, Full, topLevel = False))
                case _: Nil

            type Manifestable = ThisType | TermRef | ConstantType | TypeRef | AppliedType | TypeBounds | RecType | RefinedType | AndType
            """ This type contains all top-level types supported by Scala 2's algorithm"""

            def canManifest(tp: Manifestable, topLevel: Boolean) =
                val sym = tp.typeSymbol
                not sym.isAbstractOrParamType and hasStableErasure(tp)
                and not (topLevel and defn.isBottomClassAfterErasure(sym))

            def synthManifest(tp: Manifestable, kind: ManifestKind, topLevel: Boolean) =
                """ adapted from `syntheticClassTag`"""
                match tp:
                case defn.ArrayOf(elemTp): synthArrayManifest(elemTp, kind, topLevel)
                case TypeBounds(_, hi) if kind == Full: synthWildcardManifest(tp, hi, topLevel)
                case tp if canManifest(tp, topLevel):
                    val sym = tp.typeSymbol
                    if sym.isPrimitiveValueClass or defn.SpecialManifestClasses.contains(sym):
                        singletonManifest(sym.name.toTermName)
                    else:
                        match erasure(tp):
                        case JavaArrayType(elemTp): synthArrayManifest(escapeJavaArray(elemTp), kind, topLevel)
                        case etp:
                            val clsArg = clsOf(etp).asInstance(defn.ClassType(tp))  # cast needed to resolve overloading
                            factoryManifest(nme.classType, tp, *(clsArg :: synthArgManifests(tp)))
                case _: EmptyTree
            end synthManifest

            def manifestOfType(tp0: Type, kind: ManifestKind, topLevel: Boolean): Tree =
                match tp0.dealiasKeepAnnots:
                case (tp1: Manifestable): synthManifest(tp1, kind, topLevel)
                case tp1: EmptyTree

            def synthesize(tp: Type, kind: ManifestKind, topLevel: Boolean): Tree =
                match manifestOfType(tp, kind, topLevel):
                case EmptyTree if kind == Opt: ref(defn.NoManifestModule)
                case result: result

            match formal.argInfos:
            case arg :: Nil:
                val manifest =
                    synthesize(
                        fullyDefinedType(arg, "Manifest argument", ctx.source.atSpan(span)),
                        kind,
                        topLevel = True
                    )

                if manifest != EmptyTree:
                    report.deprecationWarning(
                        em"Compiler synthesis of Manifest and OptManifest is deprecated, instead\n                |replace with the type `scala.reflect.ClassTag[{arg}]`.\n                |Alternatively, consider using the new metaprogramming features of Scala 3,\n                |see https://docs.scala-lang.org/scala3/reference/metaprogramming.html",
                        ctx.source.atSpan(span)
                    )
                withNoErrors(manifest)
            case _: EmptyTreeNoError
    end manifestFactoryOf

    val synthesizedManifest: SpecialHandler = manifestFactoryOf(ManifestKind.Full)
    val synthesizedOptManifest: SpecialHandler = manifestFactoryOf(ManifestKind.Opt)

    val specialHandlers =
        List(
            (defn.ClassTagClass, synthesizedClassTag),
            (defn.TypeTestClass, synthesizedTypeTest),
            (defn.CanEqualClass, synthesizedCanEqual),
            (defn.ValueOfClass, synthesizedValueOf),
            (defn.TupledFunctionClass, synthesizedTupleFunction),
            (defn.Mirror_ProductClass, synthesizedProductMirror),
            (defn.Mirror_SumClass, synthesizedSumMirror),
            (defn.MirrorClass, synthesizedMirror),
            (defn.ManifestClass, synthesizedManifest),
            (defn.OptManifestClass, synthesizedOptManifest),
            (defn.SingletonClass, synthesizedSingleton),
            (defn.PreciseClass, synthesizedPrecise),
            (defn.SpecializedClass, synthesizedSpecialized)
        )

    def tryAll(formal: Type, span: Span)(using Context): TreeWithErrors =
        def recur(handlers: SpecialHandlers): TreeWithErrors =
            match handlers:
            case (cls, handler) :: rest:
                def baseWithRefinements(tp: Type): Type =
                    match tp.dealias:
                    case (tp: RefinedType): tp.derivedRefinedType(parent = baseWithRefinements(tp.parent))
                    case _: tp.baseType(cls)

                val base = baseWithRefinements(formal)

                val result =
                    if (base <:< formal.widenExpr):
                        # With the subtype test we enforce that the searched type `formal` is of the right form
                        handler(base, span)
                    else: EmptyTreeNoError

                orElse(result, recur(rest))
            case Nil: EmptyTreeNoError

        val result = recur(specialHandlers)
        clearErrorsIfNotEmpty(result)
end Synthesizer

object Synthesizer:
    type TreeWithErrors = (Tree, List[String])
    """ Tuple used to store the synthesis result with a list of errors."""

    private inline def withNoErrors(inline tree: => Tree): TreeWithErrors =
        try: (tree, List.empty)
        except TypeError as tp: withErrors(tp.getMessage)

    private def withErrors(errors: *String): TreeWithErrors = (EmptyTree, errors.toList)
    private val EmptyTreeNoError: TreeWithErrors = withNoErrors(EmptyTree)

    private def orElse(treeWithErrors1: TreeWithErrors, treeWithErrors2: => TreeWithErrors): TreeWithErrors =
        match treeWithErrors1:
        case (tree, errors) if tree `eq` genericEmptyTree:
            val (tree2, errors2) = treeWithErrors2
            (tree2, errors ::: errors2)
        case _: treeWithErrors1

    private def clearErrorsIfNotEmpty(treeWithErrors: TreeWithErrors) =
        match treeWithErrors:
        case (tree, _) if tree `eq` genericEmptyTree: treeWithErrors
        case (tree, _): withNoErrors(tree)
end Synthesizer
