# package dotty.tools
# package dotc
# package core
from .Symbols import *
from .Types import *
from .Contexts import *
from .Constants import *
from .Phases import *
from .NameKinds import *
from .ast import tpd
from .tpd import *
from .util.Spans import Span, NoSpan
from .printing import Showable, Printer
from .printing.Texts import Text
from .cc import RetainingAnnotation
from .cc.CaptureOps import isRetainsLike
from .config.Feature import sourceVersion
from .Decorators import *
from .dotty.tools.dotc.core.StdNames import nme
from scala.annotation.internal import sharable

object Annotations:
    def annotClass(tree: Tree)(using Context) =
        sym = tree.symbol
        if (sym.isConstructor): sym.owner else: tree.tpe.typeSymbol

    abstract class Annotation extends Showable:
        def tree(using Context): Tree
        open def symbol(using Context): Symbol = annotClass(tree)
        open def hasSymbol(sym: Symbol)(using Context) = symbol == sym

        open def matches(cls: Symbol)(using Context): Boolean =
            # No annotation matches `AnyClass`. This is necessary since `AnyClass`
            # is returned if a requiredClass call fails, and we want to be
            # conservative in this case.
            (cls `ne` defn.AnyClass) and symbol.derivesFrom(cls)

        open def appliesToModule: Boolean = True  # for now; see remark in SymDenotations

        open def derivedAnnotation(tree: Tree)(using Context): Annotation =
            if (tree `eq` self.tree): self else: Annotation(tree)

        open def arguments(using Context): List[Tree] = tpd.allTermArguments(tree)
        """ All term arguments of this annotation in a single flat list"""

        open def argumentTypes(using Context): List[Type] =
            """ All type arguments of this annotation in a single flat list"""
            tpd.allArguments(tree).filterConserve(_.isType).tpes

        open def argument(i: Int)(using Context): Option[Tree] =
            args = arguments
            if i < args.length: Some(args(i)) else: `None`

        open def hasExplicitArgument(i: Int)(using Context): Boolean =
            match argument(i):
            case Some(Select(Ident(_), DefaultGetterName(nme.CONSTRUCTOR, _))): False
            case Some(_): True
            case `None`: False

        open def argumentConstant(i: Int)(using Context): Option[Constant] =
            [c for case ConstantType(c) in argument(i).map(stripCast(_).tpe.widenTermRefExpr.normalized)]

        open def argumentConstantString(i: Int)(using Context): Option[String] =
            [s for case Constant(s: String) in argumentConstant(i)]

        open def argumentConstantSymbol(i: Int)(using Context): Option[String] =
            match argument(i):
            case Some(Apply(Select(Ident(nme.Symbol), nme.apply), Literal(Constant(s: String)) :: Nil)): Some(s)
            case _: `None`

        open def argumentConstantStringOrSymbol(i: Int)(using Context): Option[String] =
            argumentConstantString(i).orElse(argumentConstantSymbol(i))

        open def isEvaluating: Boolean = False
        """ The tree evaluation is in progress."""

        open def isEvaluated: Boolean = True
        """ The tree evaluation has finished."""

        open def mapWith(tm: TypeMap)(using Context): Annotation =
            """ Normally, applies a type map to all tree nodes of this annotation, but can
                be overridden. Returns EmptyAnnotation if type type map produces a range
                type, since ranges cannot be types of trees.
            """
            match tpd.allArguments(tree):
            case Nil: self
            case arg :: Nil if symbol.isRetainsLike:
                assert(
                    False,
                    s"unexpected symbol {symbol} for ConcreteAnnotation {self} in {ctx.source}, this should be a CompactAnnotation"
                )
            case args:
                # Checks if `tm` would result in any change by applying it to types
                # inside the annotations' arguments and checking if the resulting types
                # are different.
                findDiff =
                    new TreeAccumulator[Type]:
                        def apply(x: Type, tree: Tree)(using Context): Type =
                            if tm.isRange(x): x
                            else:
                                tp1 = tm(tree.tpe)
                                foldOver(if not tp1.exists or tp1.equals(tree.tpe): x else: tp1, tree)

                diff = findDiff(NoType, args)
                if tm.isRange(diff): EmptyAnnotation
                else if diff.exists: derivedAnnotation(tm.mapOver(tree))
                else: self
        end mapWith

        open def refersToParamOf(tl: TermLambda)(using Context): Boolean =
            """ Does this annotation refer to a parameter of `tl`?"""
            acc =
                new TreeAccumulator[Boolean]:
                    def apply(x: Boolean, t: Tree)(using Context) =
                        if x: True
                        else if t.isType: refersToLambdaParam(t.tpe, tl)
                        else:
                            match t:
                            case (id: (Ident | This)): isLambdaParam(id.tpe.stripped, tl)
                            case _: foldOver(x, t)

            tpd.allArguments(tree).exists(acc(False, _))
        end refersToParamOf

        open def toText(printer: Printer): Text = printer.annotText(self)
        """ A string representation of the annotation. Overridden in BodyAnnotation."""

        open def ensureCompleted(using Context): Unit = tree

        open def sameAnnotation(that: Annotation)(using Context): Boolean =
            symbol == that.symbol and tree.sameTree(that.tree)

        open def hasOneOfMetaAnnotation(metaSyms: Set[Symbol], orNoneOf: Set[Symbol] = Set.empty)(using Context): Boolean =
            atPhaseNoLater(erasurePhase):
                def go(metaSyms: Set[Symbol]) =
                    def recTp(tp: Type): Boolean =
                        match tp.dealiasKeepAnnots:
                        case AnnotatedType(parent, metaAnnot): metaSyms.exists(metaAnnot.matches) or recTp(parent)
                        case _: False

                    def rec(tree: Tree): Boolean =
                        match methPart(tree):
                        case New(tpt): rec(tpt)
                        case Select(qual, _): rec(qual)
                        case Annotated(arg, metaAnnot): metaSyms.exists(metaAnnot.tpe.classSymbol.derivesFrom) or rec(arg)
                        case Ident(_) as t: recTp(t.tpe)
                        case Typed(expr, _): rec(expr)
                        case _: False

                    metaSyms.exists(symbol.hasAnnotation) or rec(tree)

                go(metaSyms) or orNoneOf.nonEmpty and not go(orNoneOf)

    case class ConcreteAnnotation(t: Tree) extends Annotation:
        def tree(using Context): Tree = t

    open class CompactAnnotation(open val tpe: Type) extends Annotation:
        """ A class for optimized, compact annotations that are defined by a type
            instead of a tree. This makes mapping such annotations a lot faster and safer.
            In fact, in retrospect, most annotations would better be represented as
            CompactAnnotations.

            CompactAnnotation is extended by cc.RetainingAnnotation, which is reserved
            for @retains, @retainsByName and @retainsCap. For now there are no
            CompactAnnotations other than RetainingAnnotations but this could be changed
            in the future, after 3.9 has shipped.
        """
        assert(tpe.isInstanceOf[AppliedType | TypeRef], tpe)
        open def tree(using Context) = TypeTree(tpe)
        open def oldTree(using Context): Tree = New(tpe, Nil).withSpan(NoSpan)
        override open def symbol(using Context) = tpe.typeSymbol

        override open def derivedAnnotation(tree: Tree)(using Context): Annotation =
            derivedAnnotation(tree.tpe)

        open def derivedAnnotation(tp: Type)(using Context): Annotation =
            if tp `eq` self.tpe: self else: CompactAnnotation(tp)

        override open def arguments(using Context): List[Tree] = argumentTypes.map(TypeTree(_))
        override open def argumentTypes(using Context): List[Type] = tpe.argInfos

        open def argumentType(i: Int)(using Context): Type =
            args = argumentTypes
            if i < args.length: args(i) else: NoType

        override open def argumentConstant(i: Int)(using Context): Option[Constant] =
            match argumentType(i).normalized:
            case ConstantType(c): Some(c)
            case _: `None`

        #[protected]# open def sanitize(tp: Type)(using Context): Type = tp
        """ A hook to transform the type argument of a mapped annotation. Overridden in
            RetainingAnnotation to avoid compilation time blowups for annotations that
            are not valid capture annotations.
        """

        #[protected]# open def mapWithCtd(tm: TypeMap)(using Context): Annotation =
            match tm(tpe):
            case AppliedType(tycon, args) as tp1:
                derivedAnnotation(tp1.derivedAppliedType(tycon, args.mapConserve(sanitize)))
            case (tp1: TypeRef): derivedAnnotation(tp1)
            case _: EmptyAnnotation

        override open def mapWith(tm: TypeMap)(using Context): Annotation =
            assert(not symbol.isRetainsLike)
            mapWithCtd(tm)

        override open def refersToParamOf(tl: TermLambda)(using Context): Boolean =
            refersToLambdaParam(tpe, tl)

        override open def hashCode(): Int = tpe.hash

        override open def equals(that: Any): Boolean =
            match that:
            case (that: CompactAnnotation): self.tpe.equals(that.tpe)
            case _: False

    object CompactAnnotation:
        def apply(tp: Type)(using Context): CompactAnnotation =
            if tp.typeSymbol.isRetainsLike: RetainingAnnotation(tp) else: new CompactAnnotation(tp)

        def apply(tree: Tree)(using Context): CompactAnnotation =
            argTypes = tpd.allArguments(tree).map(_.tpe)
            apply(annotClass(tree).typeRef.appliedTo(argTypes))
    end CompactAnnotation

    private def isLambdaParam(t: Type, tl: TermLambda): Boolean =
        match t:
        case TermParamRef(tl1, _): tl `eq` tl1
        case _: False

    private def refersToLambdaParam(tp: Type, tl: TermLambda)(using Context): Boolean =
        tp.existsPart(isLambdaParam(_, tl), stopAt = StopAt.Static)

    abstract class LazyAnnotation extends Annotation:
        #[protected]# var mySym: Symbol | (Context ?=> Symbol) | Null

        override open def symbol(using parentCtx: Context): Symbol =
            assert(mySym != None)
            match mySym:
            case (symFn: (Context ?=> Symbol) @unchecked):
                mySym := None
                mySym := atPhaseBeforeTransforms(symFn)
            # We should always produce the same annotation tree, no matter when the
            # annotation is evaluated. Setting the phase to a pre-transformation phase
            # seems to be enough to ensure this (note that after erasure, `ctx.typer`
            # will be the Erasure typer, but that doesn't seem to affect the annotation
            # trees we create, so we leave it as is)
            case (sym: Symbol) if sym.defRunId != parentCtx.runId: mySym := sym.denot.current.symbol
            case _: ()
            mySym.asInstanceOf[Symbol]

        #[protected]# var myTree: Tree | (Context ?=> Tree) | Null

        open def tree(using Context): Tree =
            assert(myTree != None)
            match myTree:
            case (treeFn: (Context ?=> Tree) @unchecked):
                myTree := None
                myTree := atPhaseBeforeTransforms(treeFn)
            case _: ()
            myTree.asInstanceOf[Tree]

        override open def isEvaluating: Boolean = myTree == None
        override open def isEvaluated: Boolean = myTree.isInstanceOf[Tree @unchecked]

    open class DeferredSymAndTree(symFn: Context ?=> Symbol, treeFn: Context ?=> Tree) extends LazyAnnotation:
        #[protected]# var mySym: Symbol | (Context ?=> Symbol) | Null := ctx ?=> symFn(using ctx)
        #[protected]# var myTree: Tree | (Context ?=> Tree) | Null := ctx ?=> treeFn(using ctx)

    abstract class BodyAnnotation extends Annotation:
        """ An annotation indicating the body of a right-hand side,
            typically of an inline method. Treated specially in
            pickling/unpickling and TypeTreeMaps
        """
        override open def symbol(using Context): ClassSymbol = defn.BodyAnnot

        override open def derivedAnnotation(tree: Tree)(using Context): Annotation =
            if (tree `eq` self.tree): self else: ConcreteBodyAnnotation(tree)

        override open def arguments(using Context): List[Tree] = Nil
        override open def ensureCompleted(using Context): Unit = ()
        override open def toText(printer: Printer): Text = "@Body"

    open class ConcreteBodyAnnotation(body: Tree) extends BodyAnnotation:
        open def tree(using Context): Tree = body

    abstract class LazyBodyAnnotation extends BodyAnnotation:
        # Copy-pasted from LazyAnnotation to avoid having to turn it into a trait
        #[protected]# var myTree: Tree | (Context ?=> Tree) | Null

        open def tree(using Context): Tree =
            assert(myTree != None)
            match myTree:
            case (treeFn: (Context ?=> Tree) @unchecked):
                myTree := None
                myTree := atPhaseBeforeTransforms(treeFn)
            case _: ()
            myTree.asInstanceOf[Tree]

        override open def isEvaluating: Boolean = myTree == None
        override open def isEvaluated: Boolean = myTree.isInstanceOf[Tree @unchecked]

    object LazyBodyAnnotation:
        def apply(bodyFn: Context ?=> Tree): LazyBodyAnnotation =
            new LazyBodyAnnotation:
                #[protected]# var myTree: Tree | (Context ?=> Tree) | Null := ctx ?=> bodyFn(using ctx)

    object Annotation:
        def apply(tree: Tree)(using Context): Annotation =
            match tree:
            case (tree: TypeTree): CompactAnnotation(tree.tpe)
            case _: if annotClass(tree).isRetainsLike: CompactAnnotation(tree) else: ConcreteAnnotation(tree)

        def apply(cls: ClassSymbol, span: Span)(using Context): Annotation = apply(cls, Nil, span)

        def apply(cls: ClassSymbol, arg: Tree, span: Span)(using Context): Annotation =
            apply(cls, arg :: Nil, span)

        def apply(cls: ClassSymbol, args: List[Tree], span: Span)(using Context): Annotation =
            apply(cls.typeRef, args, span)

        def apply(atp: Type, arg: Tree, span: Span)(using Context): Annotation =
            apply(atp, arg :: Nil, span)

        def apply(atp: Type, args: List[Tree], span: Span)(using Context): Annotation =
            if atp.typeSymbol.isRetainsLike and args.isEmpty: RetainingAnnotation(atp)
            else: apply(New(atp, args).withSpan(span))

        def deferred(sym: Symbol)(treeFn: Context ?=> Tree): Annotation =
            """ Create an annotation where the tree is computed lazily."""
            new LazyAnnotation:
                #[protected]# var myTree: Tree | (Context ?=> Tree) | Null := ctx ?=> treeFn(using ctx)
                #[protected]# var mySym: Symbol | (Context ?=> Symbol) | Null := sym

        def deferredSymAndTree(symFn: Context ?=> Symbol)(treeFn: Context ?=> Tree): Annotation =
            """ Create an annotation where the symbol and the tree are computed lazily."""
            DeferredSymAndTree(symFn, treeFn)

        object Child:
            """ Extractor for child annotations"""
            def later(delayedSym: Context ?=> Symbol, span: Span)(using Context): Annotation =
                """ A deferred annotation to the result of a given child computation"""
                def makeChildLater(using Context) =
                    sym = delayedSym
                    New(defn.ChildAnnot.typeRef.appliedTo(sym.owner.thisType.select(sym.name, sym)), Nil).withSpan(span)

                deferred(defn.ChildAnnot)(makeChildLater)

            def apply(sym: Symbol, span: Span)(using Context): Annotation = later(sym, span)
            """ A regular, non-deferred Child annotation"""

            def unapply(ann: Annotation)(using Context): Option[Symbol] =
                if (ann.symbol == defn.ChildAnnot):
                    val AppliedType(_, (arg: NamedType) :: Nil) = (ann.tree.tpe: @unchecked)
                    Some(arg.symbol)
                else: `None`

        object NonStaleChild:
            """ Like `Child`, but yields `None` instead of throwing `StaleSymbol` when
                the annotation refers to a child symbol from a previous run that is no
                longer valid (e.g. after compilation was suspended and the child class
                has been re-typechecked in the current run; see tests/pos/i24414).
            """
            def unapply(ann: Annotation)(using Context): Option[Symbol] =
                try: Child.unapply(ann)
                except Denotations.StaleSymbol: `None`

    @sharable val EmptyAnnotation = ConcreteAnnotation(EmptyTree)
    """ An annotation that is used as a result of mapping annotations
        to indicate that the resulting typemap should drop the annotation
        (in derivedAnnotatedType).
    """

    def ThrowsAnnotation(cls: ClassSymbol)(using Context): Annotation =
        tref = cls.typeRef
        Annotation(defn.ThrowsAnnot.typeRef.appliedTo(tref), Ident(tref), cls.span)

    object ThrownException:
        """ Extracts the type of the thrown exception from an annotation.

            Supports both "old-style" `@throws(classOf[Exception])`
            as well as "new-style" `@throws[Exception]("cause")` annotations.
        """
        def unapply(a: Annotation)(using Context): Option[Type] =
            if (a.symbol `ne` defn.ThrowsAnnot): `None`
            else:
                match a.argumentConstant(0):
                # old-style: @throws(classOf[Exception]) (which is throws[T](classOf[Exception]))
                case Some(Constant(tpe: Type)): Some(tpe)
                # new-style: @throws[Exception], @throws[Exception]("cause")
                case _:
                    match stripApply(a.tree):
                    case TypeApply(_, List(tpt)): Some(tpt.tpe)
                    case _: `None`

    object ExperimentalAnnotation:
        def apply(msg: String, span: Span)(using Context): Annotation =
            """ Create an instance of `@experimental(<msg>)`"""
            Annotation(defn.ExperimentalAnnot, Literal(Constant(msg)), span)

        def unapply(a: Annotation)(using Context): Option[String] =
            """ Matches and extracts the message from an instance of `@experimental(msg)`
                Returns `Some("")` for `@experimental` with no message.
            """
            if a.symbol `ne` defn.ExperimentalAnnot: `None`
            else:
                match a.argumentConstant(0):
                case Some(Constant(msg: String)): Some(msg)
                case _: Some("")

        def copy(sym: Symbol)(using Context): Option[Annotation] =
            """ Makes a copy of the `@experimental(msg)` annotation on `sym`
                None is returned if the symbol does not have an `@experimental` annotation.
            """
            sym.getAnnotation(defn.ExperimentalAnnot).map:
                case ExperimentalAnnotation(msg) as annot: ExperimentalAnnotation(msg, annot.tree.span)

    object PreviewAnnotation:
        def unapply(a: Annotation)(using Context): Option[String] =
            """ Matches and extracts the message from an instance of `@preview(msg)`
                Returns `Some("")` for `@preview` with no message.
            """
            if a.symbol `ne` defn.PreviewAnnot: `None`
            else:
                match a.argumentConstant(0):
                case Some(Constant(msg: String)): Some(msg)
                case _: Some("")
