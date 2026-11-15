# package dotty.tools
# package dotc
# package core
from Decorators import *
from Symbols import *
from Types import *
from Flags import *
from Contexts import ctx
from dotty.tools.dotc.reporting import trace
from config.Feature import migrateTo3
from config.Printers import *

trait PatternTypeConstrainer:
    val self: TypeComparer
    private val _self_ : {self} = self

    def constrainPatternType(pat: Type, scrut: Type, forceInvariantRefinement: Boolean = False): Boolean =
        " Derive type and GADT constraints that necessarily follow from a pattern with the given type matching\n a scrutinee of the given type.\n\n This function breaks down scrutinee and pattern types into subcomponents between which there must be\n a subtyping relationship, and derives constraints from those relationships. We have the following situation\n in case of a (dynamic) pattern match:\n\n      StaticScrutineeType           PatternType\n                        \\            /\n                     DynamicScrutineeType\n\n In simple cases, it must hold that `PatternType <: StaticScrutineeType`:\n\n           StaticScrutineeType\n                 |         \\\n                 |          PatternType\n                 |         /\n              DynamicScrutineeType\n\n A good example of a situation where the above must hold is when static scrutinee type is the root of an enum,\n and the pattern is an unapply of a case class, or a case object literal (of that enum).\n\n In slightly more complex cases, we may need to upcast `StaticScrutineeType`:\n\n          SharedPatternScrutineeSuperType\n                 /         \\\n  StaticScrutineeType       PatternType\n                 \\         /\n              DynamicScrutineeType\n\n This may be the case if the scrutinee is a singleton type or a path-dependent type. It is also the case\n for the following definitions:\n\n    trait Expr[T]\n    trait IntExpr extends Expr[T]\n    trait Const[T] extends Expr[T]\n\n    StaticScrutineeType = Const[T]\n    PatternType = IntExpr\n\n Union and intersection types are an additional complication - if either scrutinee or pattern are a union type,\n then the above relationships only need to hold for the \"leaves\" of the types.\n\n Finally, if pattern type contains hk-types applied to concrete types (as opposed to type variables),\n or either scrutinee or pattern type contain type member refinements, the above relationships do not need\n to hold at all. Consider (where `T1`, `T2` are unrelated traits):\n\n    StaticScrutineeType = { type T <: T1 }\n    PatternType = { type T <: T2 }\n\n In the above situation, DynamicScrutineeType can equal { type T = T1 & T2 }, but there is no useful relationship\n between StaticScrutineeType and PatternType (nor any of their subcomponents). Similarly:\n\n    StaticScrutineeType = Option[T1]\n    PatternType = Some[T2]\n\n Again, DynamicScrutineeType may equal Some[T1 & T2], and there's no useful relationship between the static\n scrutinee and pattern types. This does not apply if the pattern type is only applied to type variables,\n in which case the subtyping relationship \"heals\" the type."
        trace(i"constrainPatternType({scrut}, {pat})", gadts):
            def classesMayBeCompatible: Boolean =
                from Flags import *
                val patCls = pat.classSymbol
                val scrCls = scrut.classSymbol
                not patCls.exists or not scrCls.exists or:
                    if (patCls.`is`(Final)): patCls.derivesFrom(scrCls)
                    else if (scrCls.`is`(Final)): scrCls.derivesFrom(patCls)
                    else if (not patCls.`is`(Flags.Trait) and not scrCls.`is`(Flags.Trait)):
                        patCls.derivesFrom(scrCls) or scrCls.derivesFrom(patCls)
                    else: True

            def tryConstrainSimplePatternType(pat: Type, scrut: Type) =
                val patCls = pat.classSymbol
                val scrCls = scrut.classSymbol
                patCls.exists and scrCls.exists and (patCls.derivesFrom(scrCls) or scrCls.derivesFrom(patCls))
                and constrainSimplePatternType(pat, scrut, forceInvariantRefinement)

            def constrainUpcasted(scrut: Type): Boolean =
                trace(i"constrainUpcasted({scrut})", gadts):
                    # Fold a list of types into an AndType
                    def buildAndType(xs: List[Type]): Type =
                        @annotation.tailrec def recur(acc: Type, rem: List[Type]): Type =
                            match rem:
                            case Nil: acc
                            case x :: rem: recur(AndType(acc, x), rem)

                        match xs:
                        case Nil: NoType
                        case x :: xs: recur(x, xs)

                    match scrut:
                    case (scrut: TypeRef) if scrut.symbol.isClass:
                        # consider all parents
                        val parents = scrut.parents
                        val andType = buildAndType(parents)
                        not andType.exists or constrainPatternType(pat, andType)
                    case AppliedType(tycon: TypeRef, _) as scrut if tycon.symbol.isClass:
                        val patCls = pat.classSymbol

                        # find all shared parents in the inheritance hierarchy between pat and scrut
                        def allParentsSharedWithPat(tp: Type, tpClassSym: ClassSymbol): List[Symbol] =
                            var parents := tpClassSym.info.parents
                            if parents.nonEmpty and parents.head.classSymbol == defn.ObjectClass: parents := parents.tail
                            parents `flatMap` local:
                                tp =>
                                    val sym = tp.classSymbol.asClass
                                    if patCls.derivesFrom(sym): List(sym) else: allParentsSharedWithPat(tp, sym)

                        val allSyms = allParentsSharedWithPat(tycon, tycon.symbol.asClass)
                        val baseClasses = allSyms `map` scrut.baseType
                        val andType = buildAndType(baseClasses)
                        not andType.exists or constrainPatternType(pat, andType)
                    case _:
                        def tryGadtBounds =
                            match scrut:
                            case (scrut: TypeRef):
                                match ctx.gadt.bounds(scrut.symbol):
                                case (tb: TypeBounds):
                                    val hi = tb.hi
                                    constrainPatternType(pat, hi)
                                case None: True
                            case _: True

                        def trySuperType =
                            val upcasted: Type =
                                match scrut:
                                case (scrut: TypeProxy): scrut.superType
                                case _: NoType

                            if (upcasted.exists): tryConstrainSimplePatternType(pat, upcasted) or constrainUpcasted(upcasted)
                            else: True

                        tryGadtBounds and trySuperType

            def dealiasDropNonmoduleRefs(tp: Type): Type =
                match tp.dealias:
                case (tp: TermRef):
                    # we drop TermRefs that don't have a class symbol, as they can't
                    # meaningfully participate in GADT reasoning and just get in the way.
                    # Their info could, for an example, be an AndType. One example where
                    # this is important is an enum case that extends its parent and an
                    # additional trait - argument-less enum cases desugar to vals.
                    # See run/enum-Tree.scala.
                    if tp.classSymbol.exists: tp else: tp.info
                case FlexibleType(hi): dealiasDropNonmoduleRefs(hi)
                case tp: tp

            match dealiasDropNonmoduleRefs(scrut):
            case OrType(scrut1, scrut2):
                either(constrainPatternType(pat, scrut1), constrainPatternType(pat, scrut2))
            case AndType(scrut1, scrut2):
                constrainPatternType(pat, scrut1) and constrainPatternType(pat, scrut2)
            case (scrut: RefinedOrRecType): constrainPatternType(pat, scrut.stripRefinement)
            case scrut:
                match dealiasDropNonmoduleRefs(pat):
                case OrType(pat1, pat2):
                    either(constrainPatternType(pat1, scrut), constrainPatternType(pat2, scrut))
                case AndType(pat1, pat2): constrainPatternType(pat1, scrut) and constrainPatternType(pat2, scrut)
                case (pat: RefinedOrRecType): constrainPatternType(pat.stripRefinement, scrut)
                case pat:
                    tryConstrainSimplePatternType(pat, scrut) or classesMayBeCompatible and constrainUpcasted(scrut)

    def constrainSimplePatternType(patternTp: Type, scrutineeTp: Type, forceInvariantRefinement: Boolean): Boolean =
        """ Constrain "simple" patterns (see `constrainPatternType`).

            This function expects to receive two types (scrutinee and pattern), both
            of which have class symbols, one of which is derived from another. If the
            type "being derived from" is an applied type, it will 1) "upcast" both
            types to an applied type with the same constructor and 2) infer
            constraints for the applied types' arguments that follow from both
            types being inhabited by one value (the scrutinee).

            Importantly, note that the pattern type may contain type variables, which
            are used to infer type arguments to Unapply trees.

            ## Invariant refinement
            Essentially, we say that `D[B] extends C[B]` s.t. refines parameter `A` of `trait C[A]` invariantly if
            when `c: C[T]` and `c` is instance of `D`, then necessarily `c: D[T]`. This is violated if `A` is variant:

               ```
               trait C[+A]
               trait D[+B](val b: B) extends C[B]
               trait E extends D[Any](0) with C[String]
               ```

            `E` is a counter-example to the above - if `e: E`, then `e: C[String]` and `e` is instance of `D`, but
            it is false that `e: D[String]`! This is a problem if we're constraining a pattern like the below:

               def foo[T](c: C[T]): T = c match {
                 case d: D[t] => d.b
               }

            It'd be unsound for us to say that `t <: T`, even though that follows from `D[t] <: C[T]`.
            Note, however, that if `D` was a final class, we *could* rely on that relationship.
            To support typical case classes, we also assume that this relationship holds for them and their parent traits.
            This is enforced by checking that classes inheriting from case classes do not extend the parent traits of those
            case classes without also appropriately extending the relevant case class
            (see `RefChecks#checkCaseClassInheritanceInvariant`).
        """
        def refinementIsInvariant(tp: Type): Boolean =
            match tp:
            case (tp: SingletonType): True
            case (tp: ClassInfo): tp.cls.`is`(Final) or tp.cls.`is`(Case)
            case (tp: TypeProxy): refinementIsInvariant(tp.superType)
            case _: False

        def widenVariantParams(tp: Type) =
            match tp:
            case AppliedType(tycon, args) as tp:
                val args1 =
                    args.zipWithConserve(tycon.typeParams): (arg, tparam) =>
                        if (tparam.paramVarianceSign != 0): TypeBounds.empty else: arg

                tp.derivedAppliedType(tycon, args1)
            case tp: tp

        val patternCls = patternTp.classSymbol
        val scrutineeCls = scrutineeTp.classSymbol
        # NOTE: we already know that there is a derives-from relationship in either direction
        val base = if patternCls.derivesFrom(scrutineeCls): scrutineeCls else: patternCls
        val pt = patternTp.baseType(base)
        val tp = scrutineeTp.baseType(base)

        val assumeInvariantRefinement =
            migrateTo3 or forceInvariantRefinement or refinementIsInvariant(patternTp)

        trace(i"constraining simple pattern type {tp} >:< {pt}", gadts, (res: Boolean) => i"{res} gadt = {ctx.gadt}"):
            match (tp, pt):
            case (AppliedType(tyconS, argsS), AppliedType(tyconP, argsP)):
                rollbackConstraintsUnless:
                    tyconS.typeParams.lazyZip(argsS).lazyZip(argsP).forall: (param, argS, argP) =>
                        val variance = param.paramVarianceSign
                        # As a special case, when pattern and scrutinee types have the same type constructor,
                        # we infer better bounds for pattern-bound abstract types.
                        if variance == 0 or assumeInvariantRefinement or argP.typeSymbol.isPatternBound and patternTp.classSymbol == scrutineeTp.classSymbol:
                            val TypeBounds(loS, hiS) = argS.bounds
                            val TypeBounds(loP, hiP) = argP.bounds
                            var res := True
                            if variance < 1: res &&= isSubType(loS, hiP)
                            if variance > -1: res &&= isSubType(loP, hiS)
                            res
                        else: True
            case _:
                # Give up if we don't get AppliedType, e.g. if we upcasted to Any.
                # Note that this doesn't mean that patternTp, scrutineeTp cannot possibly
                # be co-inhabited, just that we cannot extract information out of them directly
                # and should upcast.
                False
