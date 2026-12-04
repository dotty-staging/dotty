# package dotty.tools
# package dotc
# package typer
from .dotty.tools.dotc.ast.Trees import *
from .dotty.tools.dotc.ast import tpd, untpd
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core import Mode
from .dotty.tools.dotc.core.Names import Name, TermName
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core import TypeErasure
from .util.Spans import *
from .core.Symbols import *
from .transform import ValueClasses
from .ErrorReporting import *
from .reporting import *
from .reporting.messages import ReassignmentToVal
from .inlines import Inlines

object Dynamic:
    private def isDynamicMethod(name: Name): Boolean =
        name == nme.applyDynamic or name == nme.selectDynamic or name == nme.updateDynamic
        or name == nme.applyDynamicNamed

    def isDynamicExpansion(tree: untpd.RefTree)(using Context): Boolean =
        """ Is `tree` a reference over `Dynamic` that should be expanded to a
            dynamic `applyDynamic`, `selectDynamic`, `updateDynamic`, or `applyDynamicNamed` call?
        """
        isDynamicMethod(tree.name) or tree.matchWith:
            case Select(Apply(fun: untpd.RefTree, _), nme.apply) if defn.isContextFunctionClass(fun.symbol.owner): isDynamicExpansion(fun)
            case Select(qual, nme.apply): isDynamicMethod(qual.symbol.name) and tree.span.isSynthetic
            case _: False

    object Unapply:
        def unapply(tree: tpd.Tree): Option[List[tpd.Tree]] =
            match tree:
            case TypeApply(Select(qual, name), _) if name == nme.asInstanceOfPM: unapply(qual)
            case Apply(Apply(Select(selectable, fname), Literal(Constant(name)) :: restArgs), _ :: implicits) if fname == nme.applyDynamic and (name == "unapply" or name == "unapplySeq"):
                Some(selectable :: (restArgs ::: implicits))
            case _: `None`

trait Dynamic:
    """ Handles programmable member selections of `Dynamic` instances and values
        with structural types. Two functionalities:

       1. Translates selection that does not typecheck according to the scala.Dynamic rules:
          foo.bar(baz) = quux                   ~~> foo.selectDynamic(bar).update(baz, quux)
          foo.bar = baz                         ~~> foo.updateDynamic("bar")(baz)
          foo.bar(x = bazX, y = bazY, baz, ...) ~~> foo.applyDynamicNamed("bar")(("x", bazX), ("y", bazY), ("", baz), ...)
          foo.bar(baz0, baz1, ...)              ~~> foo.applyDynamic(bar)(baz0, baz1, ...)
          foo.bar                               ~~> foo.selectDynamic(bar)

        The first matching rule of is applied.

       2. Translates member selections on structural types to calls of `selectDynamic`
          or `applyDynamic` on a `Selectable` instance. @See handleStructural.
    """
    val self: Typer & Applications
    private val _self_ : {self} = self
    from .Dynamic import *
    from .tpd import *

    open def typedDynamicApply(tree: untpd.Apply, isInsertedApply: Boolean, pt: Type)(using Context): Tree =
        """ Translate selection that does not typecheck according to the normal rules into a applyDynamic/applyDynamicNamed.
              ```
              foo.bar(baz0, baz1, ...)                       ~~> foo.applyDynamic(bar)(baz0, baz1, ...)
              foo.bar[T0, ...](baz0, baz1, ...)              ~~> foo.applyDynamic[T0, ...](bar)(baz0, baz1, ...)
              foo.bar(x = bazX, y = bazY, baz, ...)          ~~> foo.applyDynamicNamed("bar")(("x", bazX), ("y", bazY), ("", baz), ...)
              foo.bar[T0, ...](x = bazX, y = bazY, baz, ...) ~~> foo.applyDynamicNamed[T0, ...]("bar")(("x", bazX), ("y", bazY), ("", baz), ...)
              ```
        """
        def typedDynamicApply(qual: untpd.Tree, name: Name, selSpan: Span, targs: List[untpd.Tree]): Tree =
            def isNamedArg(arg: untpd.Tree): Boolean =
                match arg:
                case NamedArg(_, _): True
                case _: False

            args = tree.args
            dynName = if (args.exists(isNamedArg)): nme.applyDynamicNamed else: nme.applyDynamic
            if (dynName == nme.applyDynamicNamed and untpd.endsInSpread(args)):
                errorTree(tree, em"applyDynamicNamed does not support passing a vararg parameter")
            else:
                def namedArgTuple(name: String, arg: untpd.Tree) = untpd.Tuple(List(Literal(Constant(name)), arg))

                def namedArgs =
                    args.map:
                        case NamedArg(argName, arg): namedArgTuple(argName.toString, arg)
                        case arg: namedArgTuple("", arg)

                args1 = if (dynName == nme.applyDynamic): args else: namedArgs
                typedApply(untpd.Apply(coreDynamic(qual, dynName, name, selSpan, targs), args1), pt)

        if (isInsertedApply):
            match tree.fun:
            case TypeApply(fun, targs): typedDynamicApply(fun, nme.apply, fun.span, targs)
            case fun: typedDynamicApply(fun, nme.apply, fun.span, Nil)
        else:
            match tree.fun:
            case Select(qual, name) as sel if not isDynamicMethod(name):
                typedDynamicApply(qual, name, sel.span, Nil)
            case TypeApply(Select(qual, name) as sel, targs) if not isDynamicMethod(name):
                typedDynamicApply(qual, name, sel.span, targs)
            case _: errorTree(tree, em"Dynamic insertion not applicable")

    open def typedDynamicSelect(tree: untpd.Select, targs: List[untpd.Tree], pt: Type)(using Context): Tree =
        """ Translate selection that does not typecheck according to the normal rules into a selectDynamic.
              ```
              foo.bar          ~~> foo.selectDynamic(bar)
              foo.bar[T0, ...] ~~> foo.selectDynamic[T0, ...](bar)
              ```

            Note: inner part of translation foo.bar(baz) = quux ~~> foo.selectDynamic(bar).update(baz, quux) is achieved
            through an existing transformation of in typedAssign [foo.bar(baz) = quux ~~> foo.bar.update(baz, quux)].
        """
        typedApply(coreDynamic(tree.qualifier, nme.selectDynamic, tree.name, tree.span, targs), pt)

    open def typedDynamicAssign(tree: untpd.Assign, pt: Type)(using Context): Tree =
        """ Translate selection that does not typecheck according to the normal rules into a updateDynamic.
              foo.bar = baz ~~> foo.updateDynamic(bar)(baz)
        """
        def typedDynamicAssign(qual: untpd.Tree, name: Name, selSpan: Span, targs: List[untpd.Tree]): Tree =
            typedApply(untpd.Apply(coreDynamic(qual, nme.updateDynamic, name, selSpan, targs), tree.rhs), pt)

        match tree.lhs:
        case Select(qual, name) as sel if not isDynamicMethod(name):
            typedDynamicAssign(qual, name, sel.span, Nil)
        case TypeApply(Select(qual, name) as sel, targs) if not isDynamicMethod(name):
            typedDynamicAssign(qual, name, sel.span, targs)
        case lhs:
            name =
                match lhs:
                case (nt: NameTree): nt.name
                case _: lhs.symbol.name

            errorTree(tree, ReassignmentToVal(name, pt))

    private def coreDynamic(qual: untpd.Tree, dynName: Name, name: Name, selSpan: Span, targs: List[untpd.Tree])(using Context): untpd.Apply =
        select = untpd.Select(qual, dynName).withSpan(selSpan)
        selectWithTypes = if (targs.isEmpty): select else: untpd.TypeApply(select, targs)
        untpd.Apply(selectWithTypes, Literal(Constant(name.toString)))

    extension (tpe: Type) open def isReflectSelectableTypeRef(using Context): Boolean = tpe <:< defn.ReflectSelectableTypeRef

    open def handleStructural(tree: Tree)(using Context) =
        """ Handle reflection-based dispatch for members of structural types.

            Given `x.a`, where `x` is of (widened) type `T` (a value type or a nullary method type),
            and `x.a` is of type `U`, map `x.a` to the equivalent of:

            ```scala
            x1.selectDynamic("a").asInstanceOf[U]
            ```
            where `x1` is `x` adapted to `Selectable`.

            Given `x.a(a11, ..., a1n)...(aN1, ..., aNn)`, where `x.a` is of (widened) type
            `(T11, ..., T1n)...(TN1, ..., TNn): R`, it is desugared to:

            ```scala
            x1.applyDynamic("a")(a11, ..., a1n, ..., aN1, ..., aNn)
              .asInstanceOf[R]
            ```
            If this call resolves to an `applyDynamic` method that takes a `Class[?]*` as second
            parameter, we further rewrite this call to
            scala```
            x1.applyDynamic("a", c11, ..., c1n, ..., cN1, ... cNn)
                            (a11, ..., a1n, ..., aN1, ..., aNn)
              .asInstanceOf[R]
            ```
            where c11, ..., cNn are the classOf constants representing the erasures of T11, ..., TNn.

            It's an error if U is neither a value nor a method type, or a dependent method
            type
        """
        val Select(qual, name) as fun = (funPart(tree): @unchecked)
        vargss = termArgss(tree)

        def handleRepeated(base: untpd.Tree, possiblyCurried: List[List[Tree]], isReflectSelectable: Boolean) =
            args =
                possiblyCurried.flatten.map: t =>
                    clzSym = t.tpe.resultType.classSymbol
                    if clzSym.isDerivedValueClass and isReflectSelectable:
                        underlying = ValueClasses.valueClassUnbox(clzSym.asClass).asTerm
                        tpd.Select(t, underlying.name)
                    else: t

            handledFlat =
                if isReflectSelectable: List(untpd.TypedSplice(tpd.repeatedSeq(args, TypeTree(defn.AnyType))))
                else if args.isEmpty: List()
                else: List(untpd.TypedSplice(tpd.repeatedSeq(args, TypeTree(args.map(_.tpe).reduce(_ | _)))))

            untpd.Apply(base, handledFlat)

        def structuralCall(selectorName: TermName, classOfs: => List[Tree]) =
            selectable = adapt(qual, defn.SelectableClass.typeRef | defn.DynamicClass.typeRef)

            # ($qual: Selectable).$selectorName("$name")
            base =
                untpd.Apply(
                    untpd.Select(untpd.TypedSplice(selectable), selectorName).withSpan(fun.span),
                    (Literal(Constant(name.encode.toString)) :: Nil).map(untpd.TypedSplice(_))
                )

            scall =
                if (vargss.isEmpty): base
                else:
                    handleRepeated(
                        base,
                        vargss,
                        qual.tpe.isReflectSelectableTypeRef or selectable.tpe.isReflectSelectableTypeRef
                    )

            # If function is an `applyDynamic` that takes a Class* parameter,
            # add `classOfs`.
            def addClassOfs(tree: Tree): Tree =
                match tree:
                case Apply(fn: Apply, args): cpy.Apply(tree)(addClassOfs(fn), args)
                case Apply(Select(_, nme.applyDynamic) as fn, nameArg :: _ :: Nil):
                    match fn.tpe.widen:
                    case (mt: MethodType):
                        match mt.paramInfos:
                        case _ :: classOfsParam :: Nil if classOfsParam.isRepeatedParam and classOfsParam.argInfos.head.isRef(defn.ClassClass):
                            jlClassType = defn.ClassClass.typeRef.appliedTo(TypeBounds.empty)
                            cpy.Apply(tree)(fn, nameArg :: seqToRepeated(SeqLiteral(classOfs, TypeTree(jlClassType))) :: Nil)
                        case _: tree
                    case other: tree
                case _: tree

            # We type the application of `applyDynamic` without inlining (arguments are already typed and inlined),
            # to be able to add the add the Class arguments before we inline the method.
            call = addClassOfs(withMode(Mode.NoInline)(typed(scall)))
            if Inlines.needsInlining(call): Inlines.inlineCall(call) else: call

        def fail(reason: String): Tree =
            errorTree(tree, em"Structural access not allowed on method {name} because it {reason}")

        extension (tree: Tree):
            def maybeBoxingCast(tpe: Type) =
                """ The implementations of `selectDynamic` and `applyDynamic` in `scala.reflect.SelectDynamic` have no information about the expected return type of a value/method which was declared in the refinement,
                    only the JVM type after erasure can be obtained through reflection, e.g.

                    class Foo(val i: Int) extends AnyVal
                    class Reflective extends reflect.Selectable
                    val reflective = new Reflective {
                      def foo = Foo(1) // Foo at compile time, java.lang.Integer in reflection
                    }

                    Because of that reflective access cannot be implemented properly in `scala.reflect.SelectDynamic` itself
                    because it's not known there if the value should be wrapped in a value class constructor call or not.
                    Hence the logic of wrapping is performed here, relying on the fact that the implementations of `selectDynamic` and `applyDynamic` in `scala.reflect.SelectDynamic` are final.
                """
                maybeBoxed =
                    if tpe.classSymbol.isDerivedValueClass and qual.tpe.isReflectSelectableTypeRef:
                        genericUnderlying = ValueClasses.valueClassUnbox(tpe.classSymbol.asClass)
                        underlying = tpe.select(genericUnderlying).widen.resultType
                        New(tpe.widen.dealias, tree.cast(underlying) :: Nil)
                    else: tree

                maybeBoxed.cast(tpe)

        match fun.tpe.widen:
        case (tpe: ValueType): structuralCall(nme.selectDynamic, Nil).maybeBoxingCast(fun.tpe.widenExpr)
        case (tpe: MethodType):
            def isDependentMethod(tpe: Type): Boolean =
                match tpe:
                case (tpe: MethodType):
                    tpe.isParamDependent or tpe.isResultDependent or isDependentMethod(tpe.resultType)
                case _: False

            if (isDependentMethod(tpe)): fail(i"has a method type with inter-parameter dependencies")
            else:
                # The erasure of an `Array[T]` parameter is a `JavaArrayType`, which is not a
                # Scala type expressible at the source level and cannot be pickled in a
                # class-literal constant. Rewrite it back to the Scala `Array[T]` form, which
                # re-erases to the same JVM class at code generation time.
                def classOfs =
                    if tpe.paramInfoss.nestedExists(not TypeErasure.hasStableErasure(_)):
                        fail(i"has a parameter type with an unstable erasure") :: Nil
                    else:
                        TypeErasure.erasure(tpe).asInstanceOf[MethodType].paramInfos.map: tpe =>
                            if tpe.widen.classSymbol.isDerivedValueClass:
                                clsOf(ValueClasses.valueClassUnbox(tpe.classSymbol.asClass).info)
                            else: clsOf(TypeErasure.escapeJavaArray(tpe))

                structuralCall(nme.applyDynamic, classOfs).maybeBoxingCast(tpe.finalResultType)
        # (@allanrenucci) I think everything below is dead code
        case (_: PolyType): fail("is polymorphic")
        case tpe: fail(i"has an unsupported type: {tpe}")
