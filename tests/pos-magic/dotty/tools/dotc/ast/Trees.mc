# package dotty.tools
# package dotc
# package ast
from .core import *
from .Types import *
from .Names import *
from .NameOps import *
from .Flags import *
from .util.Spans import *
from .Contexts import *
from .Constants import *
from .typer import ConstFold, ProtoTypes
from .SymDenotations import *
from .Symbols import *
from .Denotations import *
from .StdNames import *
from .Comments import *
from .collection.mutable import ListBuffer
from .printing import Printer
from .printing.Texts import Text
from .util import Stats, Attachment, Property, SourceFile, NoSource, SrcPos, SourcePosition
from .config import Config
from .config.Printers import overload
from .annotation.internal import sharable
from .annotation.unchecked import uncheckedVariance
from .annotation import constructorOnly
from .compiletime import uninitialized
from .Decorators import *
from .staging.StagingLevel import *

object Trees:
    type Untyped = Type | Null

    @sharable var ntrees: Int := 0
    """ The total number of created tree nodes, maintained if Stats.enabled"""

    val DocComment: Property.StickyKey[Comments.Comment] = Property.StickyKey()
    """ Property key for trees with documentation strings attached"""

    val Backquoted: Property.StickyKey[Unit] = Property.StickyKey()
    """ Property key for backquoted identifiers and definitions"""

    val SyntheticUnit: Property.StickyKey[Unit] = Property.StickyKey()

    val CaptureVar: Property.StickyKey[Unit] = Property.StickyKey()
    """ Property key for marking capture-set variables and members"""

    abstract class Tree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends Positioned, SrcPos, Product, Attachment.Container, printing.Showable:
        """ Trees take a parameter indicating what the type of their `tpe` field
            is. Two choices: `Type` or `Untyped`.
            Untyped trees have type `Tree[Untyped]`.

            Tree typing uses a copy-on-write implementation:

             - You can never observe a `tpe` which is `null` (throws an exception)
             - So when creating a typed tree with `withType` we can re-use
               the existing tree transparently, assigning its `tpe` field.
             - It is impossible to embed untyped trees in typed ones.
             - Typed trees can be embedded in untyped ones provided they are rooted
               in a TypedSplice node.
             - Type checking an untyped tree should remove all embedded `TypedSplice`
               nodes.
        """
        if (Stats.enabled): ntrees += 1

        type ThisTree[T <: Untyped] <: Tree[T]
        """ The type  constructor at the root of the tree"""

        #[protected]# var myTpe: T @uncheckedVariance := uninitialized

        private[dotc] open def overwriteType(tpe: T @uncheckedVariance): Unit =
            """ Destructively set the type of the tree. This should be called only when it is known that
                it is safe under sharing to do so. One use-case is in the withType method below
                which implements copy-on-write. Another use-case is in method interpolateAndAdapt in Typer,
                where we overwrite with a simplified version of the type itself.
            """
            myTpe := tpe

        def tpe: T =
            """ The type of the tree. In case of an untyped tree,
                 an UnAssignedTypeException is thrown. (Overridden by empty trees)
            """
            match myTpe:
            case None: raise UnAssignedTypeException(self)
            case t: t

        #[* Copy `tpe` attribute from tree `from` into this tree, independently
         *  whether it is null or not.
        final def copyAttr[U <: Untyped](from: Tree[U]): ThisTree[T] = {
          val t1 = this.withSpan(from.span)
          val t2 =
            if (from.myTpe != null) t1.withType(from.myTpe.asInstanceOf[Type])
            else t1
          t2.asInstanceOf[ThisTree[T]]
        }
        ]#

        open def withType(tpe: Type)(using Context): ThisTree[Type] =
            """ Return a typed tree that's isomorphic to this tree, but has given
                type. (Overridden by empty trees)
            """
            # under -Yshow-print-errors, errors might arise during printing, but they do not count as reported
            if (tpe.isInstanceOf[ErrorType]):
                assert:
                    not Config.checkUnreportedErrors or ctx.reporter.errorsReported
                    or ctx.settings.YshowPrintErrors.value
            else if (Config.checkTreesConsistent): checkChildrenTyped(productIterator)
            withTypeUnchecked(tpe)

        private def checkChildrenTyped(it: Iterator[Any])(using Context): Unit =
            """ Check that typed trees don't refer to untyped ones, except if
                 - the parent tree is an import, or
                 - the child tree is an identifier, or
                 - errors were reported
            """
            if (not self.isInstanceOf[Import[?]]):
                while (it.hasNext):
                    match it.next():
                    case (x: Ident[_]): ()  # untyped idents are used in a number of places in typed trees
                    case (x: Tree[_]): assert(x.hasType or ctx.reporter.errorsReported, s"{self} has untyped child {x}")
                    case (xs: List[_]): checkChildrenTyped(xs.iterator)
                    case _: ()

        open def withTypeUnchecked(tpe: Type): ThisTree[Type] =
            tree =
                (if (myTpe == None or (myTpe.asInstanceOf[AnyRef] `eq` tpe.asInstanceOf[AnyRef])): self else: cloneIn(source)).asInstanceOf[Tree[Type]]

            tree.overwriteType(tpe)
            tree.asInstanceOf[ThisTree[Type]]

        def hasType: Boolean = myTpe != None
        """ Does the tree have its type field set? Note: this operation is not
            referentially transparent, because it can observe the withType
            modifications. Should be used only in special circumstances (we
            need it for printing trees with optional type info).
        """

        def typeOpt: Type =
            match myTpe:
            case (tp: Type): tp
            case None: NoType

        open def denot(using Context): Denotation = NoDenotation
        """ The denotation referred to by this tree.
            Defined for `DenotingTree`s and `ProxyTree`s, NoDenotation for other
            kinds of trees
        """

        def symbol(using Context): Symbol = denot.symbol
        """ Shorthand for `denot.symbol`."""

        open def isType: Boolean = False
        """ Does this tree represent a type?"""

        open def isTerm: Boolean = False
        """ Does this tree represent a term?"""

        open def isPattern: Boolean = False
        """ Is this a legal part of a pattern which is not at the same time a term?"""

        open def isDef: Boolean = False
        """ Does this tree define a new symbol that is not defined elsewhere?"""

        open def isEmpty: Boolean = False
        """ Is this tree either the empty tree or the empty ValDef or an empty type ident?"""

        open def toList: List[Tree[T]] = self :: Nil
        """ Convert tree to a list. Gives a singleton list, except
            for thickets which return their element trees.
        """

        inline def orElse[U >: T <: Untyped](inline that: Tree[U]): Tree[U] =
            """ if this tree is the empty tree, the alternative, else this tree"""
            if (self `eq` genericEmptyTree): that else: self

        open def treeSize: Int =
            """ The number of nodes in this tree"""
            var s := 1

            def addSize(elem: Any): Unit =
                match elem:
                case (t: Tree[_]): s += t.treeSize
                case (ts: List[_]): ts `foreach` addSize
                case _: ()

            productIterator `foreach` addSize
            s

        open def foreachInThicket(op: Tree[T] => Unit): Unit = op(self)
        """ If this is a thicket, perform `op` on each of its trees
            otherwise, perform `op` ion tree itself.
        """

        override open def toText(printer: Printer): Text = printer.toText(self)

        open def sameTree(that: Tree[?]): Boolean =
            def isSame(x: Any, y: Any): Boolean =
                x.asInstanceOf[AnyRef].eq(y.asInstanceOf[AnyRef]) or:
                    match x:
                    case (x: Tree[_]):
                        match y:
                        case (y: Tree[_]): x.sameTree(y)
                        case _: False
                    case (x: List[_]):
                        match y:
                        case (y: List[_]): x.corresponds(y)(isSame)
                        case _: False
                    case _: False

            self.getClass == that.getClass and:
                it1 = self.productIterator
                it2 = that.productIterator
                it1.corresponds(it2)(isSame)

        override open def hashCode(): Int = System.identityHashCode(self)
        override open def equals(that: Any): Boolean = self `eq` that.asInstanceOf[AnyRef]

    open class UnAssignedTypeException[T <: Untyped](tree: Tree[T]) extends RuntimeException:
        override open def getMessage: String = s"type of {tree} is not assigned"

    type LazyTree[#[+]#T <: Untyped] = Tree[T] | Lazy[Tree[T]]
    type LazyTreeList[#[+]#T <: Untyped] = List[Tree[T]] | Lazy[List[Tree[T]]]

    # ------ Categories of trees -----------------------------------

    trait TypTree[+T <: Untyped] extends Tree[T]:
        """ Instances of this class are trees for which isType is definitely true.
            Note that some trees have isType = true without being TypTrees (e.g. Ident, Annotated)
        """
        type ThisTree[#[+]#T <: Untyped] <: TypTree[T]
        override open def isType: Boolean = True

    trait TermTree[+T <: Untyped] extends Tree[T]:
        """ Instances of this class are trees for which isTerm is definitely true.
            Note that some trees have isTerm = true without being TermTrees (e.g. Ident, Annotated)
        """
        type ThisTree[#[+]#T <: Untyped] <: TermTree[T]
        override open def isTerm: Boolean = True

    trait PatternTree[+T <: Untyped] extends Tree[T]:
        """ Instances of this class are trees which are not terms but are legal
            parts of patterns.
        """
        type ThisTree[#[+]#T <: Untyped] <: PatternTree[T]
        override open def isPattern: Boolean = True

    abstract class DenotingTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ Tree's denotation can be derived from its type"""
        type ThisTree[#[+]#T <: Untyped] <: DenotingTree[T]

        override open def denot(using Context): Denotation =
            match typeOpt.stripped:
            case (tpe: NamedType): tpe.denot
            case (tpe: ThisType): tpe.cls.denot
            case _: NoDenotation

    abstract class ProxyTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ Tree's denot/isType/isTerm properties come from a subtree
            identified by `forwardTo`.
        """
        type ThisTree[#[+]#T <: Untyped] <: ProxyTree[T]
        def forwardTo: Tree[T]
        override open def denot(using Context): Denotation = forwardTo.denot
        override open def isTerm: Boolean = forwardTo.isTerm
        override open def isType: Boolean = forwardTo.isType

    abstract class NameTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends DenotingTree[T]:
        """ Tree has a name"""
        type ThisTree[#[+]#T <: Untyped] <: NameTree[T]
        def name: Name

    abstract class RefTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends NameTree[T]:
        """ Tree refers by name to a denotation"""
        type ThisTree[#[+]#T <: Untyped] <: RefTree[T]
        def qualifier: Tree[T]
        override open def isType: Boolean = name.isTypeName
        override open def isTerm: Boolean = name.isTermName

    trait DefTree[+T <: Untyped] extends DenotingTree[T]:
        """ Tree defines a new symbol"""
        type ThisTree[#[+]#T <: Untyped] <: DefTree[T]
        private var myMods: untpd.Modifiers | Null := None

        private[dotc] open def rawMods: untpd.Modifiers =
            match myMods:
            case None: untpd.EmptyModifiers
            case mods: mods

        open def withAnnotations(annots: List[untpd.Tree]): ThisTree[Untyped] =
            withMods(rawMods.withAnnotations(annots))

        open def withMods(mods: untpd.Modifiers): ThisTree[Untyped] =
            tree = if (myMods == None or (myMods == mods)): self else: cloneIn(source)
            tree.setMods(mods)
            tree.asInstanceOf[ThisTree[Untyped]]

        open def withFlags(flags: FlagSet): ThisTree[Untyped] = withMods(untpd.Modifiers(flags))
        open def withAddedFlags(flags: FlagSet): ThisTree[Untyped] = withMods(rawMods | flags)

        open def withAddedAnnotation(annot: Tree[Untyped]): ThisTree[Untyped] =
            withMods(rawMods.withAddedAnnotation(annot))

        open def setMods(mods: untpd.Modifiers): Unit = myMods := mods
        """ Destructively update modifiers. To be used with care."""

        override open def isDef: Boolean = True
        open def namedType: NamedType = tpe.asInstanceOf[NamedType]

    extension (mdef: untpd.DefTree) def mods: untpd.Modifiers = mdef.rawMods

    sealed trait WithEndMarker[+T <: Untyped]:
        val self: PackageDef[T] | NamedDefTree[T] | Apply[T]
        private val _self_ : {self} = self
        from .WithEndMarker import *

        def endSpan(using Context): Span =
            """ The span of the name in the end marker, or `NoSpan` if none."""
            if hasEndMarker:
                realName = srcName.stripModuleClassSuffix.lastPart
                span.withStart(span.end - realName.length)
            else: NoSpan

        #[protected]# def srcName(using Context): Name
        """ The name in source code that represents this construct,
            and is the name that the user must write to create a valid
            end marker.
            E.g., a constructor definition is terminated in the source
            code by `end this`, so its `srcName` should return `this`.
        """

        def withEndMarker(): {self} = _self_.withAttachment(HasEndMarker, ())

        def withEndMarker(copyFrom: WithEndMarker[?]): {self} =
            if copyFrom.hasEndMarker: self.withEndMarker() else: self

        def dropEndMarker(): {self} =
            _self_.removeAttachment(HasEndMarker)
            self

        def hasEndMarker: Boolean = _self_.hasAttachment(HasEndMarker)

    object WithEndMarker:
        private val HasEndMarker: Property.StickyKey[Unit] = Property.StickyKey()
        """ Property key that signals the tree was terminated
            with an `end` marker in the source code
        """
    end WithEndMarker

    abstract class NamedDefTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends NameTree[T], DefTree[T], WithEndMarker[T]:
        type ThisTree[#[+]#T <: Untyped] <: NamedDefTree[T]

        #[protected]# open def srcName(using Context): Name =
            if name == nme.CONSTRUCTOR: nme.this_
            else:
                sym = self.symbol
                if sym.isPackageObject: sym.owner.name else: name

        open def nameSpan(using Context): Span =
            """ The position of the name defined by this definition.
                This is a point position if the definition is synthetic, or a range position
                if the definition comes from source.
                It might also be that the definition does not have a position (for instance when synthesized by
                a calling chain from `viewExists`), in that case the return position is NoSpan.
                Overridden in Bind
            """
            if (span.exists):
                point = span.point
                if (rawMods.`is`(Synthetic) or span.isSynthetic or name.toTermName == nme.ERROR or srcName.`is`(NameKinds.DefaultGetterName)):
                    Span(point)
                else:
                    realName = srcName.stripModuleClassSuffix.lastPart
                    Span(point, point + realName.length, point)
            else: span

        open def namePos(using Context): SourcePosition = source.atSpan(nameSpan)
        """ The source position of the name defined by this definition.
            This is a point position if the definition is synthetic, or a range position
            if the definition comes from source.
        """

    abstract class MemberDef[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends NamedDefTree[T]:
        """ Tree defines a new symbol and carries modifiers.
            The position of a MemberDef contains only the defined identifier or pattern.
            The envelope of a MemberDef contains the whole definition and has its point
            on the opening keyword (or the next token after that if keyword is missing).
        """
        type ThisTree[#[+]#T <: Untyped] <: MemberDef[T]
        open def rawComment: Option[Comment] = getAttachment(DocComment)

        open def setComment(comment: Option[Comment]): {self} =
            comment.map(putAttachment(DocComment, _))
            self

        def name: Name

    abstract class ValOrDefDef[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends MemberDef[T], WithLazyFields:
        """ A ValDef or DefDef tree"""
        type ThisTree[#[+]#T <: Untyped] <: ValOrDefDef[T]
        def name: TermName
        def tpt: Tree[T]
        def unforcedRhs: LazyTree[T]
        def rhs(using Context): Tree[T]

    trait ValOrTypeDef[+T <: Untyped] extends MemberDef[T]:
        type ThisTree[#[+]#T <: Untyped] <: ValOrTypeDef[T]

    type ParamClause[T <: Untyped] = List[ValDef[T]] | List[TypeDef[T]]

    # ----------- Tree case classes ------------------------------------

    open case class Ident[+T <: Untyped] #[private[ast]]# (name: Name)(using @constructorOnly src: SourceFile) extends RefTree[T]:
        """ name"""
        type ThisTree[#[+]#T <: Untyped] = Ident[T]
        open def qualifier: Tree[T] = genericEmptyTree
        open def isBackquoted: Boolean = hasAttachment(Backquoted)

    open class SearchFailureIdent[+T <: Untyped] #[private[ast]]# (name: Name, expl: => String)(using @constructorOnly src: SourceFile) extends Ident[T](name):
        open def explanation = expl
        override open def toString: String = s"SearchFailureIdent({explanation})"

    case class Select[+T <: Untyped] #[private[ast]]# (qualifier: Tree[T], name: Name)(using @constructorOnly src: SourceFile) extends RefTree[T]:
        """ qualifier.name, or qualifier#name, if qualifier is a type"""
        type ThisTree[#[+]#T <: Untyped] = Select[T]

        override def denot(using Context): Denotation =
            match typeOpt:
            case ConstantType(_) if ConstFold.foldedUnops.contains(name):
                # Recover the denotation of a constant-folded selection
                qualifier.typeOpt.member(name).atSignature(Signature.NotAMethod, name)
            case _: super.denot

        def nameSpan(using Context): Span =
            if span.exists:
                point = span.point
                if name.toTermName == nme.ERROR: Span(point)  # right associative
                else if qualifier.span.exists and qualifier.span.start > span.point:
                    realName = name.stripModuleClassSuffix.lastPart
                    Span(span.start, span.start + realName.length, point)
                else if span.pointMayBeIncorrect:
                    realName = name.stripModuleClassSuffix.lastPart
                    probablyPoint = span.end - realName.length
                    Span(probablyPoint, span.end, probablyPoint)
                else: Span(point, span.end, point)
            else: span

    open class SelectWithSig[+T <: Untyped] #[private[ast]]# (qualifier: Tree[T], name: Name, open val sig: Signature)(using @constructorOnly src: SourceFile) extends Select[T](qualifier, name):
        override open def toString: String = s"SelectWithSig({qualifier}, {name}, {sig})"

    case class This[+T <: Untyped] #[private[ast]]# (qual: untpd.Ident)(using @constructorOnly src: SourceFile) extends DenotingTree[T], TermTree[T]:
        """ qual.this"""
        type ThisTree[#[+]#T <: Untyped] = This[T]

        # Denotation of a This tree is always the underlying class; needs correction for modules.
        override def denot(using Context): Denotation =
            match typeOpt:
            case TermRef(pre, _) as tpe if tpe.symbol.`is`(Module): tpe.symbol.moduleClass.denot.asSeenFrom(pre)
            case _: super.denot

    case class Super[+T <: Untyped] #[private[ast]]# (qual: Tree[T], mix: untpd.Ident)(using @constructorOnly src: SourceFile) extends ProxyTree[T], TermTree[T]:
        """ C.super[mix], where qual = C.this"""
        type ThisTree[#[+]#T <: Untyped] = Super[T]
        def forwardTo: Tree[T] = qual

    abstract class GenericApply[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends ProxyTree[T], TermTree[T]:
        type ThisTree[#[+]#T <: Untyped] <: GenericApply[T]
        val fun: Tree[T]
        val args: List[Tree[T]]
        open def forwardTo: Tree[T] = fun

    object GenericApply:
        def unapply[T <: Untyped](tree: Tree[T]): Option[(Tree[T], List[Tree[T]])] =
            match tree:
            case (tree: GenericApply[T]): Some((tree.fun, tree.args))
            case _: `None`

    enum ApplyKind:
        """ The kind of application"""
        case Regular  # r.f(x)
        case Using  # r.f(using x)
        case InfixTuple  # r f (x1, ..., xN) where N != 1; needs to be treated specially for an error message in typedApply

    case class Apply[+T <: Untyped] #[private[ast]]# (fun: Tree[T], args: List[Tree[T]])(using @constructorOnly src: SourceFile) extends GenericApply[T], WithEndMarker[T]:
        """ fun(args)"""
        type ThisTree[#[+]#T <: Untyped] = Apply[T]

        def srcName(using Context): Name =
            # Prefer stored method name when present (handles nested Apply cases)
            getAttachment(untpd.MethodName).getOrElse:
                match fun:
                case Select(_, name): name
                case Ident(name): name
                case _: nme.EMPTY

        def setApplyKind(kind: ApplyKind) =
            putAttachment(untpd.KindOfApply, kind)
            self

        def applyKind(using Context): ApplyKind =
            """ The kind of this application."""
            # The attachement is only guaranteed to be set on untyped trees.
            if hasAttachment(untpd.KindOfApply): attachment(untpd.KindOfApply)
            else:
                funTpe = fun.typeOpt
                if funTpe.exists and funTpe.widen.stripPoly.isImplicitMethod: ApplyKind.Using
                else: ApplyKind.Regular

    case class TypeApply[+T <: Untyped] #[private[ast]]# (fun: Tree[T], args: List[Tree[T]])(using @constructorOnly src: SourceFile) extends GenericApply[T]:
        """ fun[args]"""
        type ThisTree[#[+]#T <: Untyped] = TypeApply[T]

    case class Literal[+T <: Untyped] #[private[ast]]# (const: Constant)(using @constructorOnly src: SourceFile) extends Tree[T], TermTree[T]:
        """ const"""
        type ThisTree[#[+]#T <: Untyped] = Literal[T]

    case class New[+T <: Untyped] #[private[ast]]# (tpt: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T], TermTree[T]:
        """ new tpt, but no constructor call"""
        type ThisTree[#[+]#T <: Untyped] = New[T]

    case class Typed[+T <: Untyped] #[private[ast]]# (expr: Tree[T], tpt: Tree[T])(using @constructorOnly src: SourceFile) extends ProxyTree[T], TermTree[T]:
        """ expr : tpt"""
        type ThisTree[#[+]#T <: Untyped] = Typed[T]
        def forwardTo: Tree[T] = expr

    case class NamedArg[+T <: Untyped] #[private[ast]]# (name: Name, arg: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ name = arg, in a parameter list"""
        type ThisTree[#[+]#T <: Untyped] = NamedArg[T]

    case class Assign[+T <: Untyped] #[private[ast]]# (lhs: Tree[T], rhs: Tree[T])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ name = arg, outside a parameter list"""
        type ThisTree[#[+]#T <: Untyped] = Assign[T]

    open case class Block[+T <: Untyped] #[private[ast]]# (stats: List[Tree[T]], expr: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ { stats; expr }"""
        type ThisTree[#[+]#T <: Untyped] = Block[T]
        override open def isType: Boolean = expr.isType
        override open def isTerm: Boolean = not isType  # this will classify empty trees as terms, which is necessary

    case class If[+T <: Untyped] #[private[ast]]# (cond: Tree[T], thenp: Tree[T], elsep: Tree[T])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ if cond then thenp else elsep"""
        type ThisTree[#[+]#T <: Untyped] = If[T]
        def isInline = False

    open class InlineIf[+T <: Untyped] #[private[ast]]# (cond: Tree[T], thenp: Tree[T], elsep: Tree[T])(using @constructorOnly src: SourceFile) extends If(cond, thenp, elsep):
        override open def isInline = True
        override open def toString = s"InlineIf({cond}, {thenp}, {elsep})"

    case class Closure[+T <: Untyped] #[private[ast]]# (env: List[Tree[T]], meth: Tree[T], tpt: Tree[T])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ A closure with an environment and a reference to a method.
            @param env    The captured parameters of the closure
            @param meth   A ref tree that refers to the method of the closure.
                          The first (env.length) parameters of that method are filled
                          with env values.
            @param tpt    Either EmptyTree or a TypeTree. If tpt is EmptyTree the type
                          of the closure is a function type, otherwise it is the type
                          given in `tpt`, which must be a SAM type.
        """
        type ThisTree[#[+]#T <: Untyped] = Closure[T]

    case class Match[+T <: Untyped] #[private[ast]]# (selector: Tree[T], cases: List[CaseDef[T]])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ selector match { cases }"""
        type ThisTree[#[+]#T <: Untyped] = Match[T]
        def isInline = False
        def isSubMatch = False

    open class InlineMatch[+T <: Untyped] #[private[ast]]# (selector: Tree[T], cases: List[CaseDef[T]])(using @constructorOnly src: SourceFile) extends Match(selector, cases):
        override open def isInline = True
        override open def toString = s"InlineMatch({selector}, {cases})"

    class SubMatch[+T <: Untyped] #[private[ast]]# (selector: Tree[T], cases: List[CaseDef[T]])(using @constructorOnly src: SourceFile) extends Match(selector, cases):
        """ with selector match { cases }"""
        override def isSubMatch = True

    case class CaseDef[+T <: Untyped] #[private[ast]]# (pat: Tree[T], guard: Tree[T], body: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ case pat if guard => body"""
        type ThisTree[#[+]#T <: Untyped] = CaseDef[T]

    case class Labeled[+T <: Untyped] #[private[ast]]# (bind: Bind[T], expr: Tree[T])(using @constructorOnly src: SourceFile) extends NameTree[T]:
        """ label[tpt]: { expr }"""
        type ThisTree[#[+]#T <: Untyped] = Labeled[T]
        def name: Name = bind.name

    case class Return[+T <: Untyped] #[private[ast]]# (expr: Tree[T], `from`: Tree[T] = genericEmptyTree)(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ return expr
            where `from` refers to the method or label from which the return takes place
            After program transformations this is not necessarily the enclosing method, because
            closures can intervene.
        """
        type ThisTree[#[+]#T <: Untyped] = Return[T]

    case class WhileDo[+T <: Untyped] #[private[ast]]# (cond: Tree[T], body: Tree[T])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ while (cond) { body }"""
        type ThisTree[#[+]#T <: Untyped] = WhileDo[T]

    case class Try[+T <: Untyped] #[private[ast]]# (expr: Tree[T], cases: List[CaseDef[T]], finalizer: Tree[T])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ try block catch cases finally finalizer"""
        type ThisTree[#[+]#T <: Untyped] = Try[T]

    case class SeqLiteral[+T <: Untyped] #[private[ast]]# (elems: List[Tree[T]], elemtpt: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ Seq(elems)
            @param  tpt  The element type of the sequence.
        """
        type ThisTree[#[+]#T <: Untyped] = SeqLiteral[T]

    open class JavaSeqLiteral[+T <: Untyped] #[private[ast]]# (elems: List[Tree[T]], elemtpt: Tree[T])(using @constructorOnly src: SourceFile) extends SeqLiteral(elems, elemtpt):
        """ Array(elems)"""
        override open def toString: String = s"JavaSeqLiteral({elems}, {elemtpt})"

    case class Inlined[+T <: Untyped] #[private[ast]]# (call: tpd.Tree, bindings: List[MemberDef[T]], expansion: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ A tree representing inlined code.

            @param  call      Info about the original call that was inlined
                              Until PostTyper, this is the full call, afterwards only
                              a reference to the toplevel class from which the call was inlined.
            @param  bindings  Bindings for proxies to be used in the inlined code
            @param  expansion The inlined tree, minus bindings.

            The full inlined code is equivalent to

                { bindings; expansion }

            The reason to keep `bindings` separate is because they are typed in a
            different context: `bindings` represent the arguments to the inlined
            call, whereas `expansion` represents the body of the inlined function.
        """
        def inlinedFromOuterScope: Boolean = call.isEmpty
        type ThisTree[#[+]#T <: Untyped] = Inlined[T]
        override def isTerm = expansion.isTerm
        override def isType = expansion.isType

    case class Quote[+T <: Untyped] #[private[ast]]# (body: Tree[T], tags: List[Tree[T]])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ A tree representing a quote `'{ body }` or `'[ body ]`.
            `Quote`s are created by the `Parser`. In typer they can be typed as a
            `Quote` with a known `tpt` or desugared and typed as a quote pattern.

            `Quotes` are checked and transformed in the `staging`, `splicing` and `pickleQuotes`
            phases. After `pickleQuotes` phase, the only quotes that exist are in `inline`
            methods. These are dropped when we remove the inline method implementations.

            Type quotes `'[body]` from the parser are typed into `QuotePattern`s when type checking.
            TASTy files will not contain type quotes. Type quotes are used again in the `staging`
            phase to represent the reification of `Type.of[T]]`.

            Type tags `tags` are always empty before the `staging` phase. Tags for stage inconsistent
            types are added in the `staging` phase to level 0 quotes. Tags for types that refer to
            definitions in an outer quote are added in the `splicing` phase

            @param  body  The tree that was quoted
            @param  tags  Term references to instances of `Type[T]` for `T`s that are used in the quote
        """
        type ThisTree[#[+]#T <: Untyped] = Quote[T]

        def isTypeQuote = body.isType
        """ Is this a type quote `'[tpe]'"""

        def withBodyType(tpe: Type)(using Context): Quote[Type] =
            """ Set the type of the body of the quote"""
            exprType =
                #[ `Expr[T]` or `Type[T]` ]# if body.isTerm: defn.QuotedExprClass.typeRef.appliedTo(tpe)
                else: defn.QuotedTypeClass.typeRef.appliedTo(tpe)

            quoteType = #[ `Quotes ?=> Expr[T]` or `Quotes ?=> Type[T]` ]# defn.FunctionType(1, isContextual = True).appliedTo(defn.QuotesClass.typeRef, exprType)
            withType(quoteType)

    case class Splice[+T <: Untyped] #[private[ast]]# (expr: Tree[T])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ A tree representing a splice `${ expr }`

            `Splice`s are created by the `Parser`. In typer they can be typed as a
            `Splice` with a known `tpt` or desugared and typed as a quote pattern holes.

            `Splice` are checked and transformed in the `staging` and `splicing` phases.
            After `splicing` phase, the only splices that exist are in `inline`
            methods. These are dropped when we remove the inline method implementations.

            @param expr The tree that was spliced
        """
        type ThisTree[#[+]#T <: Untyped] = Splice[T]

    case class QuotePattern[+T <: Untyped] #[private[ast]]# (bindings: List[Tree[T]], body: Tree[T], quotes: Tree[T])(using @constructorOnly src: SourceFile) extends PatternTree[T]:
        """ A tree representing a quote pattern `'{ type binding1; ...; body }` or `'[ type binding1; ...; body ]`.
            `QuotePattern`s are created by the type checker when typing an `untpd.Quote` in a pattern context.

            `QuotePattern`s are checked are encoded into `unapply`s  in the `staging` phase.

             The `bindings` contain the list of quote pattern type variable definitions (`Bind`s) in the order in
             which they are defined in the source.

             @param  bindings  Type variable definitions (`Bind` tree)
             @param  body      Quoted pattern (without type variable definitions)
             @param  quotes    A reference to the given `Quotes` instance in scope
        """
        type ThisTree[#[+]#T <: Untyped] = QuotePattern[T]

    case class SplicePattern[+T <: Untyped] #[private[ast]]# (body: Tree[T], typeargs: List[Tree[T]], args: List[Tree[T]])(using @constructorOnly src: SourceFile) extends TermTree[T]:
        """ A tree representing a pattern splice `${ pattern }`, `$ident` or `$ident(args*)` in a quote pattern.

            Parser will only create `${ pattern }` and `$ident`, hence they will not have args.
            While typing, the `$ident(args*)` the args are identified and desugared into a `SplicePattern`
            containing them.

            `SplicePattern` can only be contained within a `QuotePattern`.

            @param body  The tree that was spliced
            @param typeargs The type arguments of the splice (the HOAS arguments)
            @param args  The arguments of the splice (the HOAS arguments)
        """
        type ThisTree[#[+]#T <: Untyped] = SplicePattern[T]

    open case class TypeTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends DenotingTree[T], TypTree[T]:
        """ A type tree that represents an existing or inferred type"""
        type ThisTree[#[+]#T <: Untyped] <: TypeTree[T]
        override open def isEmpty: Boolean = not hasType
        override open def toString: String = s"TypeTree{if (hasType): s"[{typeOpt}]" else: ""}"
        open def isInferred = False

    case class Hole[+T <: Untyped](override isTerm: Boolean, idx: Int, args: List[Tree[T]], content: Tree[T])(using @constructorOnly src: SourceFile) extends Tree[T]:
        """ Tree that replaces a level 1 splices in pickled (level 0) quotes.
            It is only used when pickling quotes (will never be in a TASTy file).

            @param isTerm If this hole is a term, otherwise it is a type hole.
            @param idx The index of the hole in it's enclosing level 0 quote.
            @param args The arguments of the splice to compute its content
            @param content Lambda that computes the content of the hole. This tree is empty when in a quote pickle.
        """
        type ThisTree[#[+]#T <: Untyped] <: Hole[T]
        override def isType: Boolean = not isTerm

    open class InferredTypeTree[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends TypeTree[T]:
        """ A type tree whose type is inferred. These trees appear in two contexts
              - as an argument of a TypeApply. In that case its type is always a TypeVar
              - as a (result-)type of an inferred ValDef or DefDef.
            Every TypeVar is created as the type of one InferredTypeTree.
        """
        type ThisTree[#[+]#T <: Untyped] <: InferredTypeTree[T]
        override open def isInferred = True

    case class SingletonTypeTree[+T <: Untyped] #[private[ast]]# (ref: Tree[T])(using @constructorOnly src: SourceFile) extends DenotingTree[T], TypTree[T]:
        """ ref.type"""
        type ThisTree[#[+]#T <: Untyped] = SingletonTypeTree[T]

    case class RefinedTypeTree[+T <: Untyped] #[private[ast]]# (tpt: Tree[T], refinements: List[Tree[T]])(using @constructorOnly src: SourceFile) extends ProxyTree[T], TypTree[T]:
        """ tpt { refinements }"""
        type ThisTree[#[+]#T <: Untyped] = RefinedTypeTree[T]
        def forwardTo: Tree[T] = tpt

    case class AppliedTypeTree[+T <: Untyped] #[private[ast]]# (tpt: Tree[T], args: List[Tree[T]])(using @constructorOnly src: SourceFile) extends ProxyTree[T], TypTree[T]:
        """ tpt[args]"""
        type ThisTree[#[+]#T <: Untyped] = AppliedTypeTree[T]
        def forwardTo: Tree[T] = tpt

    case class LambdaTypeTree[+T <: Untyped] #[private[ast]]# (tparams: List[TypeDef[T]], body: Tree[T])(using @constructorOnly src: SourceFile) extends TypTree[T]:
        """ [typeparams] -> tpt

            Note: the type of such a tree is not necessarily a `HKTypeLambda`, it can
            also be a `TypeBounds` where the upper bound is an `HKTypeLambda`, and the
            lower bound is either a reference to `Nothing` or an `HKTypeLambda`,
            this happens because these trees are typed by `HKTypeLambda#fromParams` which
            makes sure to move bounds outside of the type lambda itself to simplify their
            handling in the compiler.

            You may ask: why not normalize the trees too? That way,

                LambdaTypeTree(X, TypeBoundsTree(A, B))

            would become,

                TypeBoundsTree(LambdaTypeTree(X, A), LambdaTypeTree(X, B))

            which would maintain consistency between a tree and its type. The problem
            with this definition is that the same tree `X` appears twice, therefore
            we'd have to create two symbols for it which makes it harder to relate the
            source code written by the user with the trees used by the compiler (for
            example, to make "find all references" work in the IDE).
        """
        type ThisTree[#[+]#T <: Untyped] = LambdaTypeTree[T]

    case class TermLambdaTypeTree[+T <: Untyped] #[private[ast]]# (params: List[ValDef[T]], body: Tree[T])(using @constructorOnly src: SourceFile) extends TypTree[T]:
        type ThisTree[#[+]#T <: Untyped] = TermLambdaTypeTree[T]

    case class MatchTypeTree[+T <: Untyped] #[private[ast]]# (bound: Tree[T], selector: Tree[T], cases: List[CaseDef[T]])(using @constructorOnly src: SourceFile) extends TypTree[T]:
        """ [bound] selector match { cases }"""
        type ThisTree[#[+]#T <: Untyped] = MatchTypeTree[T]

    case class ByNameTypeTree[+T <: Untyped] #[private[ast]]# (result: Tree[T])(using @constructorOnly src: SourceFile) extends TypTree[T]:
        """ => T"""
        type ThisTree[#[+]#T <: Untyped] = ByNameTypeTree[T]

    case class TypeBoundsTree[+T <: Untyped] #[private[ast]]# (lo: Tree[T], hi: Tree[T], alias: Tree[T])(using @constructorOnly src: SourceFile) extends TypTree[T]:
        """ >: lo <: hi
            >: lo <: hi = alias  for RHS of bounded opaque type
        """
        type ThisTree[#[+]#T <: Untyped] = TypeBoundsTree[T]

    case class Bind[+T <: Untyped] #[private[ast]]# (name: Name, body: Tree[T])(using @constructorOnly src: SourceFile) extends NamedDefTree[T], PatternTree[T]:
        """ name @ body"""
        type ThisTree[#[+]#T <: Untyped] = Bind[T]
        override def isType: Boolean = name.isTypeName
        override def isTerm: Boolean = name.isTermName

        override def nameSpan(using Context): Span =
            if span.exists: Span(span.start, span.start + name.length) else: span

    case class Alternative[+T <: Untyped] #[private[ast]]# (trees: List[Tree[T]])(using @constructorOnly src: SourceFile) extends PatternTree[T]:
        """ tree_1 | ... | tree_n"""
        type ThisTree[#[+]#T <: Untyped] = Alternative[T]

    case class UnApply[+T <: Untyped] #[private[ast]]# (fun: Tree[T], implicits: List[Tree[T]], patterns: List[Tree[T]])(using @constructorOnly src: SourceFile) extends ProxyTree[T], PatternTree[T]:
        """ The typed translation of `extractor(patterns)` in a pattern. The translation has the following
            components:

            @param fun       is `extractor.unapply` (or, for backwards compatibility, `extractor.unapplySeq`)
                             possibly with type parameters
            @param implicits Any implicit parameters passed to the unapply after the selector
            @param patterns  The argument patterns in the pattern match.

            It is typed with same type as first `fun` argument
            Given a match selector `sel` a pattern UnApply(fun, implicits, patterns) is roughly translated as follows

              val result = fun(sel)(implicits)
              if (result.isDefined) "match patterns against result"
        """
        type ThisTree[#[+]#T <: Untyped] = UnApply[T]
        def forwardTo = fun

    case class ValDef[+T <: Untyped] #[private[ast]]# (name: TermName, tpt: Tree[T], private var preRhs: LazyTree[T])(using @constructorOnly src: SourceFile) extends ValOrDefDef[T], ValOrTypeDef[T]:
        """ mods val name: tpt = rhs"""
        type ThisTree[#[+]#T <: Untyped] = ValDef[T]
        assert(isEmpty or (tpt `ne` genericEmptyTree))
        def unforcedRhs: LazyTree[T] = preRhs
        def forceFields()(using Context): Unit = preRhs := force(preRhs)

        def rhs(using Context): Tree[T] =
            forceFields()
            preRhs.asInstanceOf[Tree[T]]

    case class DefDef[+T <: Untyped] #[private[ast]]# (name: TermName, paramss: List[ParamClause[T]], tpt: Tree[T], private var preRhs: LazyTree[T])(using @constructorOnly src: SourceFile) extends ValOrDefDef[T]:
        """ `mods def name[tparams](vparams_1)...(vparams_n): tpt = rhs`"""
        type ThisTree[#[+]#T <: Untyped] = DefDef[T]
        assert(tpt `ne` genericEmptyTree)
        def unforcedRhs: LazyTree[T] = preRhs
        def forceFields()(using Context): Unit = preRhs := force(preRhs)

        def rhs(using Context): Tree[T] =
            forceFields()
            preRhs.asInstanceOf[Tree[T]]

        def leadingTypeParams(using Context): List[TypeDef[T]] =
            match paramss:
            case ((tparam: TypeDef[_]) :: _ as tparams) :: _: tparams.asInstanceOf[List[TypeDef[T]]]
            case _: Nil

        def trailingParamss(using Context): List[ParamClause[T]] =
            match paramss:
            case ((tparam: TypeDef[_]) :: _) :: paramss1: paramss1
            case _: paramss

        def termParamss(using Context): List[List[ValDef[T]]] =
            (if ctx.erasedTypes: paramss else: untpd.termParamssIn(paramss)).asInstanceOf[List[List[ValDef[T]]]]

    case class TypeDef[+T <: Untyped] #[private[ast]]# (name: TypeName, rhs: Tree[T])(using @constructorOnly src: SourceFile) extends MemberDef[T], ValOrTypeDef[T]:
        """ mods class name template     or
            mods trait name template     or
            mods type name = rhs   or
            mods type name >: lo <: hi,          if rhs = TypeBoundsTree(lo, hi)      or
            mods type name >: lo <: hi = rhs     if rhs = TypeBoundsTree(lo, hi, alias) and opaque in mods
        """
        type ThisTree[#[+]#T <: Untyped] = TypeDef[T]

        def isClassDef: Boolean = rhs.isInstanceOf[Template[?]]
        """ Is this a definition of a class?"""

        def isBackquoted: Boolean = hasAttachment(Backquoted)

    open case class Template[+T <: Untyped] #[private[ast]]# (constr: DefDef[T], private var preParentsOrDerived: LazyTreeList[T], _self_ : ValDef[T], private var preBody: LazyTreeList[T])(using @constructorOnly src: SourceFile) extends DefTree[T], WithLazyFields:
        """ extends parents { self => body }
            @param preParentsOrDerived A list of parents followed by a list of derived classes,
                                       if this is of class untpd.DerivingTemplate.
                                       Typed templates only have parents.
        """
        type ThisTree[#[+]#T <: Untyped] = Template[T]

        open def forceFields()(using Context): Unit =
            preParentsOrDerived := force(preParentsOrDerived)
            preBody := force(preBody)

        open def unforcedBody: LazyTreeList[T] = preBody

        open def body(using Context): List[Tree[T]] =
            forceFields()
            preBody.asInstanceOf[List[Tree[T]]]

        open def parentsOrDerived(using Context): List[Tree[T]] =
            forceFields()
            preParentsOrDerived.asInstanceOf[List[Tree[T]]]

        open def parents(using Context): List[Tree[T]] = parentsOrDerived  # overridden by DerivingTemplate
        open def derived: List[untpd.Tree] = Nil  # overridden by DerivingTemplate

        open def selfDef: ValDef[T] = _self_
        """ The same as `self`, under a name that is not a keyword in Magic"""

    abstract class ImportOrExport[+T <: Untyped]()(using @constructorOnly src: SourceFile) extends DenotingTree[T]:
        type ThisTree[#[+]#T <: Untyped] <: ImportOrExport[T]
        val expr: Tree[T]
        val selectors: List[untpd.ImportSelector]

    case class Import[+T <: Untyped] #[private[ast]]# (expr: Tree[T], selectors: List[untpd.ImportSelector])(using @constructorOnly src: SourceFile) extends ImportOrExport[T]:
        """ import expr.selectors
            where a selector is either an untyped `Ident`, `name` or
            an untyped thicket consisting of `name` and `rename`.
        """
        type ThisTree[#[+]#T <: Untyped] = Import[T]

    case class Export[+T <: Untyped] #[private[ast]]# (expr: Tree[T], selectors: List[untpd.ImportSelector])(using @constructorOnly src: SourceFile) extends ImportOrExport[T]:
        """ export expr.selectors
            where a selector is either an untyped `Ident`, `name` or
            an untyped thicket consisting of `name` and `rename`.
        """
        type ThisTree[#[+]#T <: Untyped] = Export[T]

    case class PackageDef[+T <: Untyped] #[private[ast]]# (pid: RefTree[T], stats: List[Tree[T]])(using @constructorOnly src: SourceFile) extends ProxyTree[T], WithEndMarker[T]:
        """ package pid { stats }"""
        type ThisTree[#[+]#T <: Untyped] = PackageDef[T]
        def forwardTo: RefTree[T] = pid
        #[protected]# def srcName(using Context): Name = pid.name

    case class Annotated[+T <: Untyped] #[private[ast]]# (arg: Tree[T], annot: Tree[T])(using @constructorOnly src: SourceFile) extends ProxyTree[T]:
        """ arg @annot"""
        type ThisTree[#[+]#T <: Untyped] = Annotated[T]
        def forwardTo: Tree[T] = arg

    trait WithoutTypeOrPos[+T <: Untyped] extends Tree[T]:
        override open def withTypeUnchecked(tpe: Type): ThisTree[Type] = self.asInstanceOf[ThisTree[Type]]
        override open def span: Span = NoSpan
        override open def span_=(span: Span): Unit = ()

    case class Thicket[+T <: Untyped](trees: List[Tree[T]])(using @constructorOnly src: SourceFile) extends Tree[T], WithoutTypeOrPos[T]:
        """ Temporary class that results from translation of ModuleDefs
            (and possibly other statements).
            The contained trees will be integrated when transformed with
            a `transform(List[Tree])` call.
        """
        myTpe := NoType.asInstanceOf[T]
        type ThisTree[#[+]#T <: Untyped] = Thicket[T]

        def mapElems[U >: T <: Untyped](op: Tree[T] => Tree[U]): Thicket[U] =
            newTrees = trees.mapConserve(op)
            if (trees `eq` newTrees): self else: Thicket[U](newTrees)(using source).asInstanceOf[{self}]

        override def foreachInThicket(op: Tree[T] => Unit): Unit = trees `foreach` (_.foreachInThicket(op))
        override def isEmpty: Boolean = trees.isEmpty
        override def toList: List[Tree[T]] = flatten(trees)

        override def toString: String =
            if (isEmpty): "EmptyTree" else: "Thicket(" + trees.mkString(", ") + ")"

        override def span: Span =
            def combine(s: Span, ts: List[Tree[T]]): Span =
                match ts:
                case t :: ts1: combine(s.union(t.span), ts1)
                case nil: s

            combine(NoSpan, trees)

        override def withSpan(span: Span): {self} = mapElems(_.withSpan(span)).asInstanceOf[{self}]

    open class EmptyTree[T <: Untyped] extends Thicket(Nil)(using NoSource):
        # assert(uniqueId != 1492)
        override open def withSpan(span: Span) = raise AssertionError("Cannot change span of EmptyTree")

    open class EmptyValDef[T <: Untyped] extends ValDef[T](nme.WILDCARD, genericEmptyTree[T], genericEmptyTree[T])(using NoSource), WithoutTypeOrPos[T]:
        myTpe := NoType.asInstanceOf[T]
        setMods(untpd.Modifiers(PrivateLocal))
        override open def isEmpty: Boolean = True
        override open def withSpan(span: Span) = raise AssertionError("Cannot change span of EmptyValDef")

    @sharable val theEmptyTree = new EmptyTree[Type]
    @sharable val theEmptyValDef = new EmptyValDef[Type]
    def genericEmptyValDef[T <: Untyped]: ValDef[T] = theEmptyValDef.asInstanceOf[ValDef[T]]
    def genericEmptyTree[T <: Untyped]: Thicket[T] = theEmptyTree.asInstanceOf[Thicket[T]]

    def flatten[T <: Untyped](trees: List[Tree[T]]): List[Tree[T]] =
        def recur(buf: ListBuffer[Tree[T]] | Null, remaining: List[Tree[T]]): ListBuffer[Tree[T]] | Null =
            match remaining:
            case Thicket(elems) :: remaining1:
                var buf1 := buf
                if (buf1 == None):
                    buf1 := new ListBuffer[Tree[T]]
                    var scanned := trees
                    while (scanned `ne` remaining):
                        buf1 += scanned.head
                        scanned := scanned.tail
                recur(recur(buf1, elems), remaining1)
            case tree :: remaining1:
                if (buf != None): buf += tree
                recur(buf, remaining1)
            case nil: buf

        buf = recur(None, trees)
        if (buf != None): buf.toList else: trees

    # ----- Lazy trees and tree sequences

    trait Lazy[+T <: AnyRef]:
        """ A base trait for lazy tree fields.
            These can be instantiated with Lazy instances which
            can delay tree construction until the field is first demanded.
        """
        def complete(using Context): T

    trait WithLazyFields:
        """ A tree that can have a lazy fields.
            Such fields are variables of type `T | Lazy[T]`, for some tyope `T`.
        """
        #[protected]# open def force[T <: AnyRef](x: T | Lazy[T])(using Context): T =
            """ If `x` is lazy, computes the underlying value"""
            match x:
            case (x: Lazy[T] @unchecked): x.complete
            case (x: T @unchecked): x

        def forceFields()(using Context): Unit
        """ Assigns all lazy fields their underlying non-lazy value."""
    end WithLazyFields

    # ----- Generic Tree Instances, inherited from `tpd` and `untpd`.

    abstract class Instance[T <: Untyped]:
        private val inst: {self} = self
        type Tree = Trees.Tree[T]
        type TypTree = Trees.TypTree[T]
        type TermTree = Trees.TermTree[T]
        type PatternTree = Trees.PatternTree[T]
        type DenotingTree = Trees.DenotingTree[T]
        type ProxyTree = Trees.ProxyTree[T]
        type NameTree = Trees.NameTree[T]
        type RefTree = Trees.RefTree[T]
        type DefTree = Trees.DefTree[T]
        type NamedDefTree = Trees.NamedDefTree[T]
        type MemberDef = Trees.MemberDef[T]
        type ValOrDefDef = Trees.ValOrDefDef[T]
        type ValOrTypeDef = Trees.ValOrTypeDef[T]
        type LazyTree = Trees.LazyTree[T]
        type LazyTreeList = Trees.LazyTreeList[T]
        type ParamClause = Trees.ParamClause[T]
        type Ident = Trees.Ident[T]
        type SearchFailureIdent = Trees.SearchFailureIdent[T]
        type Select = Trees.Select[T]
        type SelectWithSig = Trees.SelectWithSig[T]
        type This = Trees.This[T]
        type Super = Trees.Super[T]
        type Apply = Trees.Apply[T]
        type TypeApply = Trees.TypeApply[T]
        type GenericApply = Trees.GenericApply[T]
        type Literal = Trees.Literal[T]
        type New = Trees.New[T]
        type Typed = Trees.Typed[T]
        type NamedArg = Trees.NamedArg[T]
        type Assign = Trees.Assign[T]
        type Block = Trees.Block[T]
        type If = Trees.If[T]
        type InlineIf = Trees.InlineIf[T]
        type Closure = Trees.Closure[T]
        type Match = Trees.Match[T]
        type InlineMatch = Trees.InlineMatch[T]
        type SubMatch = Trees.SubMatch[T]
        type CaseDef = Trees.CaseDef[T]
        type Labeled = Trees.Labeled[T]
        type Return = Trees.Return[T]
        type WhileDo = Trees.WhileDo[T]
        type Try = Trees.Try[T]
        type SeqLiteral = Trees.SeqLiteral[T]
        type JavaSeqLiteral = Trees.JavaSeqLiteral[T]
        type Inlined = Trees.Inlined[T]
        type Quote = Trees.Quote[T]
        type Splice = Trees.Splice[T]
        type QuotePattern = Trees.QuotePattern[T]
        type SplicePattern = Trees.SplicePattern[T]
        type TypeTree = Trees.TypeTree[T]
        type InferredTypeTree = Trees.InferredTypeTree[T]
        type SingletonTypeTree = Trees.SingletonTypeTree[T]
        type RefinedTypeTree = Trees.RefinedTypeTree[T]
        type AppliedTypeTree = Trees.AppliedTypeTree[T]
        type LambdaTypeTree = Trees.LambdaTypeTree[T]
        type TermLambdaTypeTree = Trees.TermLambdaTypeTree[T]
        type MatchTypeTree = Trees.MatchTypeTree[T]
        type ByNameTypeTree = Trees.ByNameTypeTree[T]
        type TypeBoundsTree = Trees.TypeBoundsTree[T]
        type Bind = Trees.Bind[T]
        type Alternative = Trees.Alternative[T]
        type UnApply = Trees.UnApply[T]
        type ValDef = Trees.ValDef[T]
        type DefDef = Trees.DefDef[T]
        type TypeDef = Trees.TypeDef[T]
        type Template = Trees.Template[T]
        type Import = Trees.Import[T]
        type Export = Trees.Export[T]
        type ImportOrExport = Trees.ImportOrExport[T]
        type PackageDef = Trees.PackageDef[T]
        type Annotated = Trees.Annotated[T]
        type Thicket = Trees.Thicket[T]
        type Hole = Trees.Hole[T]
        @sharable open val EmptyTree: Thicket = genericEmptyTree
        @sharable open val EmptyValDef: ValDef = genericEmptyValDef
        # ----- Auxiliary creation methods ------------------

        open def Thicket(): Thicket = EmptyTree
        open def Thicket(x1: Tree, x2: Tree)(using src: SourceFile): Thicket = new Thicket(x1 :: x2 :: Nil)

        open def Thicket(x1: Tree, x2: Tree, x3: Tree)(using src: SourceFile): Thicket =
            new Thicket(x1 :: x2 :: x3 :: Nil)

        open def Thicket(xs: List[Tree])(using src: SourceFile) = new Thicket(xs)

        open def flatTree(xs: List[Tree])(using src: SourceFile): Tree =
            match flatten(xs):
            case x :: Nil: x
            case ys: Thicket(ys)

        # ----- Helper classes for copying, transforming, accumulating -----------------

        val cpy: TreeCopier

        abstract class TreeCopier:
            """ A class for copying trees. The copy methods avoid creating a new tree
                If all arguments stay the same.

               Note: Some of the copy methods take a context.
               These are exactly those methods that are overridden in TypedTreeCopier
               so that they selectively retype themselves. Retyping needs a context.
            """
            #[protected]# def postProcess(tree: Tree, copied: untpd.Tree): copied.ThisTree[T]
            #[protected]# def postProcess(tree: Tree, copied: untpd.MemberDef): copied.ThisTree[T]

            #[protected]# open def sourceFile(tree: Tree): SourceFile = tree.source
            """ Source of the copied tree"""

            #[protected]# open def finalize(tree: Tree, copied: untpd.Tree): copied.ThisTree[T] =
                Stats.record(s"TreeCopier.finalize/{tree.getClass == copied.getClass}")
                postProcess(tree, copied.withSpan(tree.span).withAttachmentsFrom(tree))

            #[protected]# open def finalize(tree: Tree, copied: untpd.MemberDef): copied.ThisTree[T] =
                Stats.record(s"TreeCopier.finalize/{tree.getClass == copied.getClass}")
                postProcess(tree, copied.withSpan(tree.span).withAttachmentsFrom(tree))

            open def Ident(tree: Tree)(name: Name)(using Context): Ident =
                match tree:
                case (tree: Ident) if name == tree.name: tree
                case _: finalize(tree, untpd.Ident(name)(using sourceFile(tree)))

            open def Select(tree: Tree)(qualifier: Tree, name: Name)(using Context): Select =
                match tree:
                case (tree: Select) if (qualifier `eq` tree.qualifier) and (name == tree.name): tree
                case _:
                    tree1 =
                        match tree:
                        case (tree: SelectWithSig): untpd.SelectWithSig(qualifier, name, tree.sig)(using sourceFile(tree))
                        case _: untpd.Select(qualifier, name)(using sourceFile(tree))

                    finalize(tree, tree1)

            open def Ref(tree: RefTree)(name: Name)(using Context): RefTree =
                """ Copy Ident or Select trees"""
                match tree:
                case Ident(_): Ident(tree)(name)
                case Select(qual, _): Select(tree)(qual, name)

            open def This(tree: Tree)(qual: untpd.Ident)(using Context): This =
                match tree:
                case (tree: This) if (qual `eq` tree.qual): tree
                case _: finalize(tree, untpd.This(qual)(using sourceFile(tree)))

            open def Super(tree: Tree)(qual: Tree, mix: untpd.Ident)(using Context): Super =
                match tree:
                case (tree: Super) if (qual `eq` tree.qual) and (mix `eq` tree.mix): tree
                case _: finalize(tree, untpd.Super(qual, mix)(using sourceFile(tree)))

            open def Apply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): Apply =
                match tree:
                case (tree: Apply) if (fun `eq` tree.fun) and (args `eq` tree.args): tree
                case _: finalize(tree, untpd.Apply(fun, args)(using sourceFile(tree)))
                #.ensuring(res => res.uniqueId != 2213, s"source = $tree, ${tree.uniqueId}, ${tree.span}")

            open def TypeApply(tree: Tree)(fun: Tree, args: List[Tree])(using Context): TypeApply =
                match tree:
                case (tree: TypeApply) if (fun `eq` tree.fun) and (args `eq` tree.args): tree
                case _: finalize(tree, untpd.TypeApply(fun, args)(using sourceFile(tree)))

            open def Literal(tree: Tree)(const: Constant)(using Context): Literal =
                match tree:
                case (tree: Literal) if const == tree.const: tree
                case _: finalize(tree, untpd.Literal(const)(using sourceFile(tree)))

            open def New(tree: Tree)(tpt: Tree)(using Context): New =
                match tree:
                case (tree: New) if (tpt `eq` tree.tpt): tree
                case _: finalize(tree, untpd.New(tpt)(using sourceFile(tree)))

            open def Typed(tree: Tree)(expr: Tree, tpt: Tree)(using Context): Typed =
                match tree:
                case (tree: Typed) if (expr `eq` tree.expr) and (tpt `eq` tree.tpt): tree
                case tree: finalize(tree, untpd.Typed(expr, tpt)(using sourceFile(tree)))

            open def NamedArg(tree: Tree)(name: Name, arg: Tree)(using Context): NamedArg =
                match tree:
                case (tree: NamedArg) if (name == tree.name) and (arg `eq` tree.arg): tree
                case _: finalize(tree, untpd.NamedArg(name, arg)(using sourceFile(tree)))

            open def Assign(tree: Tree)(lhs: Tree, rhs: Tree)(using Context): Assign =
                match tree:
                case (tree: Assign) if (lhs `eq` tree.lhs) and (rhs `eq` tree.rhs): tree
                case _: finalize(tree, untpd.Assign(lhs, rhs)(using sourceFile(tree)))

            open def Block(tree: Tree)(stats: List[Tree], expr: Tree)(using Context): Block =
                match tree:
                case (tree: Block) if (stats `eq` tree.stats) and (expr `eq` tree.expr): tree
                case _: finalize(tree, untpd.Block(stats, expr)(using sourceFile(tree)))

            open def If(tree: Tree)(cond: Tree, thenp: Tree, elsep: Tree)(using Context): If =
                match tree:
                case (tree: If) if (cond `eq` tree.cond) and (thenp `eq` tree.thenp) and (elsep `eq` tree.elsep):
                    tree
                case (tree: InlineIf): finalize(tree, untpd.InlineIf(cond, thenp, elsep)(using sourceFile(tree)))
                case _: finalize(tree, untpd.If(cond, thenp, elsep)(using sourceFile(tree)))

            open def Closure(tree: Tree)(env: List[Tree], meth: Tree, tpt: Tree)(using Context): Closure =
                match tree:
                case (tree: Closure) if (env `eq` tree.env) and (meth `eq` tree.meth) and (tpt `eq` tree.tpt): tree
                case _: finalize(tree, untpd.Closure(env, meth, tpt)(using sourceFile(tree)))

            open def Match(tree: Tree)(selector: Tree, cases: List[CaseDef])(using Context): Match =
                match tree:
                case (tree: Match) if (selector `eq` tree.selector) and (cases `eq` tree.cases): tree
                case (tree: InlineMatch): finalize(tree, untpd.InlineMatch(selector, cases)(using sourceFile(tree)))
                case (tree: SubMatch): finalize(tree, untpd.SubMatch(selector, cases)(using sourceFile(tree)))
                case _: finalize(tree, untpd.Match(selector, cases)(using sourceFile(tree)))

            open def CaseDef(tree: Tree)(pat: Tree, guard: Tree, body: Tree)(using Context): CaseDef =
                match tree:
                case (tree: CaseDef) if (pat `eq` tree.pat) and (guard `eq` tree.guard) and (body `eq` tree.body):
                    tree
                case _: finalize(tree, untpd.CaseDef(pat, guard, body)(using sourceFile(tree)))

            open def Labeled(tree: Tree)(bind: Bind, expr: Tree)(using Context): Labeled =
                match tree:
                case (tree: Labeled) if (bind `eq` tree.bind) and (expr `eq` tree.expr): tree
                case _: finalize(tree, untpd.Labeled(bind, expr)(using sourceFile(tree)))

            open def Return(tree: Tree)(expr: Tree, `from`: Tree)(using Context): Return =
                match tree:
                case (tree: Return) if (expr `eq` tree.expr) and (`from` `eq` tree.`from`): tree
                case _: finalize(tree, untpd.Return(expr, `from`)(using sourceFile(tree)))

            open def WhileDo(tree: Tree)(cond: Tree, body: Tree)(using Context): WhileDo =
                match tree:
                case (tree: WhileDo) if (cond `eq` tree.cond) and (body `eq` tree.body): tree
                case _: finalize(tree, untpd.WhileDo(cond, body)(using sourceFile(tree)))

            open def Try(tree: Tree)(expr: Tree, cases: List[CaseDef], finalizer: Tree)(using Context): Try =
                match tree:
                case (tree: Try) if (expr `eq` tree.expr) and (cases `eq` tree.cases) and (finalizer `eq` tree.finalizer):
                    tree
                case _: finalize(tree, untpd.Try(expr, cases, finalizer)(using sourceFile(tree)))

            open def SeqLiteral(tree: Tree)(elems: List[Tree], elemtpt: Tree)(using Context): SeqLiteral =
                match tree:
                case (tree: JavaSeqLiteral):
                    if ((elems `eq` tree.elems) and (elemtpt `eq` tree.elemtpt)): tree
                    else: finalize(tree, untpd.JavaSeqLiteral(elems, elemtpt))
                case (tree: SeqLiteral) if (elems `eq` tree.elems) and (elemtpt `eq` tree.elemtpt): tree
                case _: finalize(tree, untpd.SeqLiteral(elems, elemtpt)(using sourceFile(tree)))

            # Positions of trees are automatically pushed down except when we reach an Inlined tree. Therefore, we
            # make sure the new expansion has a position by copying the one of the original Inlined tree.
            open def Inlined(tree: Inlined)(call: tpd.Tree, bindings: List[MemberDef], expansion: Tree)(using Context): Inlined =
                if (call `eq` tree.call) and (bindings `eq` tree.bindings) and (expansion `eq` tree.expansion): tree
                else:
                    # Copy the span from the original Inlined tree if the new expansion doesn't have a span.
                    expansionWithSpan =
                        if expansion.span.exists: expansion else: expansion.withSpan(tree.expansion.span)

                    finalize(tree, untpd.Inlined(call, bindings, expansionWithSpan)(using sourceFile(tree)))

            open def Quote(tree: Tree)(body: Tree, tags: List[Tree])(using Context): Quote =
                match tree:
                case (tree: Quote) if (body `eq` tree.body) and (tags `eq` tree.tags): tree
                case _: finalize(tree, untpd.Quote(body, tags)(using sourceFile(tree)))

            open def Splice(tree: Tree)(expr: Tree)(using Context): Splice =
                match tree:
                case (tree: Splice) if (expr `eq` tree.expr): tree
                case _: finalize(tree, untpd.Splice(expr)(using sourceFile(tree)))

            open def QuotePattern(tree: Tree)(bindings: List[Tree], body: Tree, quotes: Tree)(using Context): QuotePattern =
                match tree:
                case (tree: QuotePattern) if (bindings `eq` tree.bindings) and (body `eq` tree.body) and (quotes `eq` tree.quotes):
                    tree
                case _: finalize(tree, untpd.QuotePattern(bindings, body, quotes)(using sourceFile(tree)))

            open def SplicePattern(tree: Tree)(body: Tree, typeargs: List[Tree], args: List[Tree])(using Context): SplicePattern =
                match tree:
                case (tree: SplicePattern) if ((body `eq` tree.body) and (typeargs `eq` tree.typeargs)) & (args `eq` tree.args):
                    tree
                case _: finalize(tree, untpd.SplicePattern(body, typeargs, args)(using sourceFile(tree)))

            open def SingletonTypeTree(tree: Tree)(ref: Tree)(using Context): SingletonTypeTree =
                match tree:
                case (tree: SingletonTypeTree) if (ref `eq` tree.ref): tree
                case _: finalize(tree, untpd.SingletonTypeTree(ref)(using sourceFile(tree)))

            open def RefinedTypeTree(tree: Tree)(tpt: Tree, refinements: List[Tree])(using Context): RefinedTypeTree =
                match tree:
                case (tree: RefinedTypeTree) if (tpt `eq` tree.tpt) and (refinements `eq` tree.refinements): tree
                case _: finalize(tree, untpd.RefinedTypeTree(tpt, refinements)(using sourceFile(tree)))

            open def AppliedTypeTree(tree: Tree)(tpt: Tree, args: List[Tree])(using Context): AppliedTypeTree =
                match tree:
                case (tree: AppliedTypeTree) if (tpt `eq` tree.tpt) and (args `eq` tree.args): tree
                case _: finalize(tree, untpd.AppliedTypeTree(tpt, args)(using sourceFile(tree)))

            open def LambdaTypeTree(tree: Tree)(tparams: List[TypeDef], body: Tree)(using Context): LambdaTypeTree =
                match tree:
                case (tree: LambdaTypeTree) if (tparams `eq` tree.tparams) and (body `eq` tree.body): tree
                case _: finalize(tree, untpd.LambdaTypeTree(tparams, body)(using sourceFile(tree)))

            open def TermLambdaTypeTree(tree: Tree)(params: List[ValDef], body: Tree)(using Context): TermLambdaTypeTree =
                match tree:
                case (tree: TermLambdaTypeTree) if (params `eq` tree.params) and (body `eq` tree.body): tree
                case _: finalize(tree, untpd.TermLambdaTypeTree(params, body)(using sourceFile(tree)))

            open def MatchTypeTree(tree: Tree)(bound: Tree, selector: Tree, cases: List[CaseDef])(using Context): MatchTypeTree =
                match tree:
                case (tree: MatchTypeTree) if (bound `eq` tree.bound) and (selector `eq` tree.selector) and (cases `eq` tree.cases):
                    tree
                case _: finalize(tree, untpd.MatchTypeTree(bound, selector, cases)(using sourceFile(tree)))

            open def ByNameTypeTree(tree: Tree)(result: Tree)(using Context): ByNameTypeTree =
                match tree:
                case (tree: ByNameTypeTree) if (result `eq` tree.result): tree
                case _: finalize(tree, untpd.ByNameTypeTree(result)(using sourceFile(tree)))

            open def TypeBoundsTree(tree: Tree)(lo: Tree, hi: Tree, alias: Tree)(using Context): TypeBoundsTree =
                match tree:
                case (tree: TypeBoundsTree) if (lo `eq` tree.lo) and (hi `eq` tree.hi) and (alias `eq` tree.alias):
                    tree
                case _: finalize(tree, untpd.TypeBoundsTree(lo, hi, alias)(using sourceFile(tree)))

            open def Bind(tree: Tree)(name: Name, body: Tree)(using Context): Bind =
                match tree:
                case (tree: Bind) if (name `eq` tree.name) and (body `eq` tree.body): tree
                case _: finalize(tree, untpd.Bind(name, body)(using sourceFile(tree)))

            open def Alternative(tree: Tree)(trees: List[Tree])(using Context): Alternative =
                match tree:
                case (tree: Alternative) if (trees `eq` tree.trees): tree
                case _: finalize(tree, untpd.Alternative(trees)(using sourceFile(tree)))

            open def UnApply(tree: Tree)(fun: Tree, implicits: List[Tree], patterns: List[Tree])(using Context): UnApply =
                match tree:
                case (tree: UnApply) if (fun `eq` tree.fun) and (implicits `eq` tree.implicits) and (patterns `eq` tree.patterns):
                    tree
                case _: finalize(tree, untpd.UnApply(fun, implicits, patterns)(using sourceFile(tree)))

            open def ValDef(tree: Tree)(name: TermName, tpt: Tree, rhs: LazyTree)(using Context): ValDef =
                match tree:
                case (tree: ValDef) if (name == tree.name) and (tpt `eq` tree.tpt) and (rhs `eq` tree.unforcedRhs):
                    tree
                case _: finalize(tree, untpd.ValDef(name, tpt, rhs)(using sourceFile(tree)))

            open def DefDef(tree: Tree)(name: TermName, paramss: List[ParamClause], tpt: Tree, rhs: LazyTree)(using Context): DefDef =
                match tree:
                case (tree: DefDef) if (name == tree.name) and (paramss `eq` tree.paramss) and (tpt `eq` tree.tpt) and (rhs `eq` tree.unforcedRhs):
                    tree
                case _: finalize(tree, untpd.DefDef(name, paramss, tpt, rhs)(using sourceFile(tree)))

            open def TypeDef(tree: Tree)(name: TypeName, rhs: Tree)(using Context): TypeDef =
                match tree:
                case (tree: TypeDef) if (name == tree.name) and (rhs `eq` tree.rhs): tree
                case _: finalize(tree, untpd.TypeDef(name, rhs)(using sourceFile(tree)))

            open def Template(tree: Tree)(constr: DefDef, parents: List[Tree], derived: List[untpd.Tree], _self_ : ValDef, body: LazyTreeList)(using Context): Template =
                match tree:
                case (tree: Template) if (constr `eq` tree.constr) and (parents `eq` tree.parents) and (derived `eq` tree.derived) and (_self_ `eq` tree._self_) and (body `eq` tree.unforcedBody):
                    tree
                case tree:
                    finalize(tree, untpd.Template(constr, parents, derived, _self_, body)(using sourceFile(tree)))

            open def Import(tree: Tree)(expr: Tree, selectors: List[untpd.ImportSelector])(using Context): Import =
                match tree:
                case (tree: Import) if (expr `eq` tree.expr) and (selectors `eq` tree.selectors): tree
                case _: finalize(tree, untpd.Import(expr, selectors)(using sourceFile(tree)))

            open def Export(tree: Tree)(expr: Tree, selectors: List[untpd.ImportSelector])(using Context): Export =
                match tree:
                case (tree: Export) if (expr `eq` tree.expr) and (selectors `eq` tree.selectors): tree
                case _: finalize(tree, untpd.Export(expr, selectors)(using sourceFile(tree)))

            open def PackageDef(tree: Tree)(pid: RefTree, stats: List[Tree])(using Context): PackageDef =
                match tree:
                case (tree: PackageDef) if (pid `eq` tree.pid) and (stats `eq` tree.stats): tree
                case _: finalize(tree, untpd.PackageDef(pid, stats)(using sourceFile(tree)))

            open def Annotated(tree: Tree)(arg: Tree, annot: Tree)(using Context): Annotated =
                match tree:
                case (tree: Annotated) if (arg `eq` tree.arg) and (annot `eq` tree.annot): tree
                case _: finalize(tree, untpd.Annotated(arg, annot)(using sourceFile(tree)))

            open def Thicket(tree: Tree)(trees: List[Tree])(using Context): Thicket =
                match tree:
                case (tree: Thicket) if (trees `eq` tree.trees): tree
                case _: finalize(tree, untpd.Thicket(trees)(using sourceFile(tree)))

            open def Hole(tree: Tree)(isTerm: Boolean, idx: Int, args: List[Tree], content: Tree)(using Context): Hole =
                match tree:
                case (tree: Hole) if isTerm == tree.isTerm and idx == tree.idx and args.eq(tree.args) and content.eq(tree.content) and content.eq(tree.content):
                    tree
                case _: finalize(tree, untpd.Hole(isTerm, idx, args, content)(using sourceFile(tree)))

            # Copier methods with default arguments; these demand that the original tree
            # is of the same class as the copy. We only include trees with more than 2 elements here.
            open def If(tree: If)(cond: Tree = tree.cond, thenp: Tree = tree.thenp, elsep: Tree = tree.elsep)(using Context): If =
                If(tree: Tree)(cond, thenp, elsep)

            open def Closure(tree: Closure)(env: List[Tree] = tree.env, meth: Tree = tree.meth, tpt: Tree = tree.tpt)(using Context): Closure =
                Closure(tree: Tree)(env, meth, tpt)

            open def CaseDef(tree: CaseDef)(pat: Tree = tree.pat, guard: Tree = tree.guard, body: Tree = tree.body)(using Context): CaseDef =
                CaseDef(tree: Tree)(pat, guard, body)

            open def Try(tree: Try)(expr: Tree = tree.expr, cases: List[CaseDef] = tree.cases, finalizer: Tree = tree.finalizer)(using Context): Try =
                Try(tree: Tree)(expr, cases, finalizer)

            open def UnApply(tree: UnApply)(fun: Tree = tree.fun, implicits: List[Tree] = tree.implicits, patterns: List[Tree] = tree.patterns)(using Context): UnApply =
                UnApply(tree: Tree)(fun, implicits, patterns)

            open def ValDef(tree: ValDef)(name: TermName = tree.name, tpt: Tree = tree.tpt, rhs: LazyTree = tree.unforcedRhs)(using Context): ValDef =
                ValDef(tree: Tree)(name, tpt, rhs)

            open def DefDef(tree: DefDef)(name: TermName = tree.name, paramss: List[ParamClause] = tree.paramss, tpt: Tree = tree.tpt, rhs: LazyTree = tree.unforcedRhs)(using Context): DefDef =
                DefDef(tree: Tree)(name, paramss, tpt, rhs)

            open def TypeDef(tree: TypeDef)(name: TypeName = tree.name, rhs: Tree = tree.rhs)(using Context): TypeDef =
                TypeDef(tree: Tree)(name, rhs)

            open def Template(tree: Template)(using Context)(constr: DefDef = tree.constr, parents: List[Tree] = tree.parents, derived: List[untpd.Tree] = tree.derived, _self_ : ValDef = tree._self_, body: LazyTreeList = tree.unforcedBody): Template =
                Template(tree: Tree)(constr, parents, derived, _self_, body)

            open def Hole(tree: Hole)(isTerm: Boolean = tree.isTerm, idx: Int = tree.idx, args: List[Tree] = tree.args, content: Tree = tree.content)(using Context): Hole =
                Hole(tree: Tree)(isTerm, idx, args, content)

        #[protected]# open def skipTransform(tree: Tree)(using Context): Boolean = False
        """ Hook to indicate that a transform of some subtree should be skipped"""

        #[protected]# open def inlineContext(tree: Inlined)(using Context): Context = ctx
        """ For untyped trees, this is just the identity.
            For typed trees, a context derived form `ctx` that records `call` as the
            innermost enclosing call for which the inlined version is currently
            processed.
        """

        def localCtx(tree: Tree)(using Context): Context
        """ The context to use when mapping or accumulating over a tree"""

        open def transformCtx(tree: Tree)(using Context): Context =
            """ The context to use when transforming a tree.
               It ensures that the source is correct, and that the local context is used if
               that's necessary for transforming the whole tree.
               TODO: ensure transform is always called with the correct context as argument
               @see https://github.com/scala/scala3/pull/13880#discussion_r836395977
            """
            sourced = if tree.source.exists and tree.source != ctx.source: ctx.withSource(tree.source) else: ctx
            match tree:
            case (t: (MemberDef | PackageDef | LambdaTypeTree | TermLambdaTypeTree)): localCtx(t)(using sourced)
            case _: sourced

        abstract class TreeMap(open val cpy: TreeCopier = inst.cpy):
            private val _self_ : {self} = self

            open def transform(tree: Tree)(using Context): Tree =
                inContext(transformCtx(tree)):
                    Stats.record(s"TreeMap.transform/{getClass}")
                    if (skipTransform(tree)): tree
                    else:
                        match tree:
                        case Ident(name): tree
                        case Select(qualifier, name): cpy.Select(tree)(transform(qualifier), name)
                        case This(qual): tree
                        case Super(qual, mix): cpy.Super(tree)(transform(qual), mix)
                        case Apply(fun, args): cpy.Apply(tree)(transform(fun), transform(args))
                        case TypeApply(fun, args): cpy.TypeApply(tree)(transform(fun), transform(args))
                        case Literal(const): tree
                        case New(tpt): cpy.New(tree)(transform(tpt))
                        case Typed(expr, tpt): cpy.Typed(tree)(transform(expr), transform(tpt))
                        case NamedArg(name, arg): cpy.NamedArg(tree)(name, transform(arg))
                        case Assign(lhs, rhs): cpy.Assign(tree)(transform(lhs), transform(rhs))
                        case (blk: Block): transformBlock(blk)
                        case If(cond, thenp, elsep): cpy.If(tree)(transform(cond), transform(thenp), transform(elsep))
                        case Closure(env, meth, tpt): cpy.Closure(tree)(transform(env), transform(meth), transform(tpt))
                        case Match(selector, cases): cpy.Match(tree)(transform(selector), transformSub(cases))
                        case CaseDef(pat, guard, body): cpy.CaseDef(tree)(transform(pat), transform(guard), transform(body))
                        case Labeled(bind, expr): cpy.Labeled(tree)(transformSub(bind), transform(expr))
                        case Return(expr, _ as `from`): cpy.Return(tree)(transform(expr), transformSub(`from`))
                        case WhileDo(cond, body): cpy.WhileDo(tree)(transform(cond), transform(body))
                        case Try(block, cases, finalizer):
                            cpy.Try(tree)(transform(block), transformSub(cases), transform(finalizer))
                        case SeqLiteral(elems, elemtpt): cpy.SeqLiteral(tree)(transform(elems), transform(elemtpt))
                        case Inlined(call, bindings, expansion) as tree:
                            cpy.Inlined(tree)(call, transformSub(bindings), transform(expansion)(using inlineContext(tree)))
                        case TypeTree(): tree
                        case SingletonTypeTree(ref): cpy.SingletonTypeTree(tree)(transform(ref))
                        case RefinedTypeTree(tpt, refinements):
                            cpy.RefinedTypeTree(tree)(transform(tpt), transformSub(refinements))
                        case AppliedTypeTree(tpt, args): cpy.AppliedTypeTree(tree)(transform(tpt), transform(args))
                        case LambdaTypeTree(tparams, body): cpy.LambdaTypeTree(tree)(transformSub(tparams), transform(body))
                        case TermLambdaTypeTree(params, body):
                            cpy.TermLambdaTypeTree(tree)(transformSub(params), transform(body))
                        case MatchTypeTree(bound, selector, cases):
                            cpy.MatchTypeTree(tree)(transform(bound), transform(selector), transformSub(cases))
                        case ByNameTypeTree(result): cpy.ByNameTypeTree(tree)(transform(result))
                        case TypeBoundsTree(lo, hi, alias):
                            cpy.TypeBoundsTree(tree)(transform(lo), transform(hi), transform(alias))
                        case Bind(name, body): cpy.Bind(tree)(name, transform(body))
                        case Alternative(trees): cpy.Alternative(tree)(transform(trees))
                        case UnApply(fun, implicits, patterns):
                            cpy.UnApply(tree)(transform(fun), transform(implicits), transform(patterns))
                        case EmptyValDef: tree
                        case ValDef(name, tpt, _) as tree:
                            tpt1 = transform(tpt)
                            rhs1 = transform(tree.rhs)
                            cpy.ValDef(tree)(name, tpt1, rhs1)
                        case DefDef(name, paramss, tpt, _) as tree:
                            cpy.DefDef(tree)(name, transformParamss(paramss), transform(tpt), transform(tree.rhs))
                        case TypeDef(name, rhs) as tree: cpy.TypeDef(tree)(name, transform(rhs))
                        case Template(constr, parents, _self_, _) as tree if tree.derived.isEmpty:
                            # Currently we do not have cases where we expect `tree.derived` to contain trees for typed trees.
                            # If it is the case we will fall in `transformMoreCases` and throw an exception there.
                            # In the future we might keep the `derived` clause after typing, in that case we might want to start handling it here.
                            cpy.Template(tree)(
                                transformSub(constr),
                                transform(tree.parents),
                                Nil,
                                transformSub(_self_),
                                transformStats(tree.body, tree.symbol)
                            )
                        case Import(expr, selectors): cpy.Import(tree)(transform(expr), selectors)
                        case Export(expr, selectors): cpy.Export(tree)(transform(expr), selectors)
                        case PackageDef(pid, stats):
                            cpy.PackageDef(tree)(transformSub(pid), transformStats(stats, ctx.owner))
                        case Annotated(arg, annot): cpy.Annotated(tree)(transform(arg), transform(annot))
                        case Thicket(trees):
                            trees1 = transform(trees)
                            if (trees1 `eq` trees): tree else: Thicket(trees1)
                        case Quote(body, tags): cpy.Quote(tree)(transform(body)(using quoteContext), transform(tags))
                        case Splice(expr) as tree: cpy.Splice(tree)(transform(expr)(using spliceContext))
                        case QuotePattern(bindings, body, quotes) as tree:
                            cpy.QuotePattern(tree)(transform(bindings), transform(body)(using quoteContext), transform(quotes))
                        case SplicePattern(body, targs, args) as tree:
                            cpy.SplicePattern(tree)(transform(body)(using spliceContext), transform(targs), transform(args))
                        case Hole(isTerm, idx, args, content) as tree:
                            cpy.Hole(tree)(isTerm, idx, transform(args), transform(content))
                        case _: transformMoreCases(tree)

            open def transformStats(trees: List[Tree], exprOwner: Symbol)(using Context): List[Tree] =
                transform(trees)

            open def transformBlock(blk: Block)(using Context): Block =
                cpy.Block(blk)(transformStats(blk.stats, ctx.owner), transform(blk.expr))

            open def transform(trees: List[Tree])(using Context): List[Tree] =
                flatten(trees `mapConserve` (transform(_)))

            open def transformSub[Tr <: Tree](tree: Tr)(using Context): Tr = transform(tree).asInstanceOf[Tr]

            open def transformSub[Tr <: Tree](trees: List[Tr])(using Context): List[Tr] =
                transform(trees).asInstanceOf[List[Tr]]

            open def transformParams(params: ParamClause)(using Context): ParamClause =
                transform(params).asInstanceOf[ParamClause]

            open def transformParamss(paramss: List[ParamClause])(using Context): List[ParamClause] =
                paramss.mapConserve(transformParams)

            #[protected]# open def transformMoreCases(tree: Tree)(using Context): Tree =
                assert(ctx.reporter.errorsReported)
                tree

        abstract class TreeAccumulator[X]:
            private val _self_ : {self} = self
            # Ties the knot of the traversal: call `foldOver(x, tree))` to dive in the `tree` node.
            def apply(x: X, tree: Tree)(using Context): X

            open def apply(x: X, trees: List[Tree])(using Context): X =
                def fold(x: X, trees: List[Tree]): X =
                    match trees:
                    case tree :: rest: fold(apply(x, tree), rest)
                    case Nil: x

                fold(x, trees)

            open def foldOver(x: X, tree: Tree)(using Context): X =
                ctx.handleRecursive("folding over", tree):
                    if (tree.source != ctx.source and tree.source.exists):
                        foldOver(x, tree)(using ctx.withSource(tree.source))
                    else:
                        Stats.record(s"TreeAccumulator.foldOver/{getClass}")
                        match tree:
                        case Ident(name): x
                        case Select(qualifier, name): self(x, qualifier)
                        case This(qual): x
                        case Super(qual, mix): self(x, qual)
                        case Apply(fun, args): self(self(x, fun), args)
                        case TypeApply(fun, args): self(self(x, fun), args)
                        case Literal(const): x
                        case New(tpt): self(x, tpt)
                        case Typed(expr, tpt): self(self(x, expr), tpt)
                        case NamedArg(name, arg): self(x, arg)
                        case Assign(lhs, rhs): self(self(x, lhs), rhs)
                        case Block(stats, expr): self(self(x, stats), expr)
                        case If(cond, thenp, elsep): self(self(self(x, cond), thenp), elsep)
                        case Closure(env, meth, tpt): self(self(self(x, env), meth), tpt)
                        case Match(selector, cases): self(self(x, selector), cases)
                        case CaseDef(pat, guard, body): self(self(self(x, pat), guard), body)
                        case Labeled(bind, expr): self(self(x, bind), expr)
                        case Return(expr, _ as `from`): self(self(x, expr), `from`)
                        case WhileDo(cond, body): self(self(x, cond), body)
                        case Try(block, handler, finalizer): self(self(self(x, block), handler), finalizer)
                        case SeqLiteral(elems, elemtpt): self(self(x, elems), elemtpt)
                        case Inlined(call, bindings, expansion) as tree:
                            self(self(x, bindings), expansion)(using inlineContext(tree))
                        case TypeTree(): x
                        case SingletonTypeTree(ref): self(x, ref)
                        case RefinedTypeTree(tpt, refinements): self(self(x, tpt), refinements)
                        case AppliedTypeTree(tpt, args): self(self(x, tpt), args)
                        case LambdaTypeTree(tparams, body): inContext(localCtx(tree))(self(self(x, tparams), body))
                        case TermLambdaTypeTree(params, body): inContext(localCtx(tree))(self(self(x, params), body))
                        case MatchTypeTree(bound, selector, cases): self(self(self(x, bound), selector), cases)
                        case ByNameTypeTree(result): self(x, result)
                        case TypeBoundsTree(lo, hi, alias): self(self(self(x, lo), hi), alias)
                        case Bind(name, body): self(x, body)
                        case Alternative(trees): self(x, trees)
                        case UnApply(fun, implicits, patterns): self(self(self(x, fun), implicits), patterns)
                        case ValDef(_, tpt, _) as tree: inContext(localCtx(tree))(self(self(x, tpt), tree.rhs))
                        case DefDef(_, paramss, tpt, _) as tree:
                            inContext(localCtx(tree))(self(self(paramss.foldLeft(x)(apply), tpt), tree.rhs))
                        case TypeDef(_, rhs): inContext(localCtx(tree))(self(x, rhs))
                        case Template(constr, _, _self_, _) as tree if tree.derived.isEmpty:
                            self(self(self(self(x, constr), tree.parents), _self_), tree.body)
                        case Import(expr, _): self(x, expr)
                        case Export(expr, _): self(x, expr)
                        case PackageDef(pid, stats): self(self(x, pid), stats)(using localCtx(tree))
                        case Annotated(arg, annot): self(self(x, arg), annot)
                        case Thicket(ts): self(x, ts)
                        case Quote(body, tags): self(self(x, body)(using quoteContext), tags)
                        case Splice(expr): self(x, expr)(using spliceContext)
                        case QuotePattern(bindings, body, quotes):
                            self(self(self(x, bindings), body)(using quoteContext), quotes)
                        case SplicePattern(body, typeargs, args):
                            self(self(self(x, body)(using spliceContext), typeargs), args)
                        case Hole(_, _, args, content): self(self(x, args), content)
                        case _: foldMoreCases(x, tree)

            open def foldMoreCases(x: X, tree: Tree)(using Context): X =
                assert(
                    ctx.reporter.hasUnreportedErrors or ctx.reporter.errorsReported or ctx.mode.`is`(Mode.Interactive),
                    tree
                )
                # In interactive mode, errors might come from previous runs.
                # In case of errors it may be that typed trees point to untyped ones.
                # The IDE can still traverse inside such trees, either in the run where errors
                # are reported, or in subsequent ones.
                x

        abstract class TreeTraverser extends TreeAccumulator[Unit]:
            def traverse(tree: Tree)(using Context): Unit
            open def traverse(trees: List[Tree])(using Context) = apply((), trees)
            open def apply(x: Unit, tree: Tree)(using Context): Unit = traverse(tree)
            #[protected]# open def traverseChildren(tree: Tree)(using Context): Unit = foldOver((), tree)

        open class DeepFolder[X](f: (X, Tree) => X) extends TreeAccumulator[X]:
            """ Fold `f` over all tree nodes, in depth-first, prefix order"""
            open def apply(x: X, tree: Tree)(using Context): X = foldOver(f(x, tree), tree)

        open class ShallowFolder[X](f: (X, Tree) => X) extends TreeAccumulator[X]:
            """ Fold `f` over all tree nodes, in depth-first, prefix order, but don't visit
                subtrees where `f` returns a different result for the root, i.e. `f(x, root) ne x`.
            """
            open def apply(x: X, tree: Tree)(using Context): X =
                x1 = f(x, tree)
                if (x1.asInstanceOf[AnyRef] `ne` x.asInstanceOf[AnyRef]): x1 else: foldOver(x1, tree)

        open def rename(tree: NameTree, newName: Name)(using Context): tree.ThisTree[T] =
            tree.matchWith:
                case (tree: Ident): cpy.Ident(tree)(newName)
                case (tree: Select): cpy.Select(tree)(tree.qualifier, newName)
                case (tree: Bind): cpy.Bind(tree)(newName, tree.body)
                case (tree: ValDef): cpy.ValDef(tree)(name = newName.asTermName)
                case (tree: DefDef): cpy.DefDef(tree)(name = newName.asTermName)
                case (tree: TypeDef): cpy.TypeDef(tree)(name = newName.asTypeName)
            .asInstanceOf[tree.ThisTree[T]]

        object TypeDefs:
            def unapply(xs: List[Tree]): Option[List[TypeDef]] =
                match xs:
                case (x: TypeDef) :: _: Some(xs.asInstanceOf[List[TypeDef]])
                case _: `None`

        object ValDefs:
            def unapply(xs: List[Tree]): Option[List[ValDef]] =
                match xs:
                case Nil: Some(Nil)
                case (x: ValDef) :: _: Some(xs.asInstanceOf[List[ValDef]])
                case _: `None`

        object DisjointUnion:
            def unapply(tpt: Tree)(using Context): Option[List[Type]] =
                match tpt.tpe:
                case OrType(_, _) as t:
                    types = collectAltTypes(t)
                    if isDisjoint(types): Some(types) else: `None`
                case _: `None`

            def isDisjoint(types: List[Type])(using Context): Boolean =
                types.combinations(2).forall:
                    case one :: another :: Nil: not (one <:< another) and not (another <:< one)
                    case _: False

            private def collectAltTypes(t: Type)(using Context): List[Type] =
                match t:
                case OrType(tp1, tp2): (collectAltTypes(tp1) ::: collectAltTypes(tp2))
                case _: List(t)

        open def termParamssIn(paramss: List[ParamClause]): List[List[ValDef]] =
            match paramss:
            case ValDefs(vparams) :: paramss1:
                paramss2 = termParamssIn(paramss1)
                if paramss2 `eq` paramss1: paramss.asInstanceOf[List[List[ValDef]]] else: vparams :: paramss2
            case _ :: paramss1: termParamssIn(paramss1)
            case nil: Nil

        open def joinParams(tparams: List[TypeDef], paramss: List[ParamClause]): List[ParamClause] =
            """ If `tparams` is non-empty, add it to the left `paramss`, merging
                it with a leading type parameter list of `paramss`, if one exists.
            """
            if tparams.isEmpty: paramss
            else:
                match paramss:
                case TypeDefs(tparams1) :: paramss1: (tparams ++ tparams1) :: paramss1
                case _: tparams :: paramss

        open def isTermOnly(paramss: List[ParamClause]): Boolean =
            match paramss:
            case Nil: True
            case params :: paramss1:
                match params:
                case (param: untpd.TypeDef) :: _: False
                case _: isTermOnly(paramss1)

        open def asTermOnly(paramss: List[ParamClause]): List[List[ValDef]] =
            assert(isTermOnly(paramss))
            paramss.asInstanceOf[List[List[ValDef]]]

        #[protected]# def funProto(args: List[Tree], resType: Type)(using Context): ProtoTypes.FunProto
        """ Delegate to FunProto or FunProtoTyped depending on whether the prefix is `untpd` or `tpd`."""

        open def applyOverloaded(receiver: tpd.Tree, method: TermName, args: List[Tree], targs: List[Type], expectedType: Type)(using parentCtx: Context): tpd.Tree =
            """ Construct the application `$receiver.$method[$targs]($args)` using overloading resolution
                to find a matching overload of `$method` if necessary.
                This is useful when overloading resolution needs to be performed in a phase after typer.
                Note that this will not perform any kind of implicit search.

                @param expectedType  An expected type of the application used to guide overloading resolution
            """
            witness val ctx: Context = parentCtx.retractMode(Mode.ImplicitsEnabled)
            from .dotty.tools.dotc.ast.tpd import select, appliedToTypes
            typer = ctx.typer
            proto = funProto(args, expectedType)
            denot = receiver.tpe.member(method)
            if not denot.exists:
                overload.println(i"members = {receiver.tpe.decls}")
                report.error(em"no member {receiver} . {method}", receiver.srcPos)

            selected =
                if (denot.isOverloaded):
                    def typeParamCount(tp: Type) =
                        match tp.widen:
                        case (tp: PolyType): tp.paramInfos.length
                        case _: 0

                    allAlts =
                        denot.alternatives.map(denot => TermRef(receiver.tpe, denot.symbol)).filter(tr => typeParamCount(tr) == targs.length).filter:
                            _.widen.matchWith:
                                case MethodTpe(_, _, x: MethodType): not x.isImplicitMethod
                                case _: True

                    alternatives = ctx.typer.resolveOverloaded(allAlts, proto)
                    assert(
                        alternatives.size == 1,
                        i"{if (alternatives.isEmpty): "no" else: "multiple"} overloads available for " + i"{method} on {receiver.tpe.widenDealiasKeepAnnots} with targs: {targs}%, %; args: {args}%, %; expectedType: {expectedType}." + i"all alternatives: {allAlts.map(_.symbol.showDcl).mkString(", ")}\n" + i"matching alternatives: {alternatives.map(_.symbol.showDcl).mkString(", ")}."
                    )
                    # this is parsed from bytecode tree. there's nothing user can do about it
                    alternatives.head
                else: TermRef(receiver.tpe, denot.symbol)

            fun = receiver.select(selected).appliedToTypes(targs)
            apply = untpd.Apply(fun, args)
            typer.ApplyTo(apply, fun, selected, proto, expectedType)

        open def resolveConstructor(atp: Type, args: List[Tree])(using Context): tpd.Tree =
            targs = atp.argTypes
            withoutMode(Mode.PatternOrTypeBits):
                applyOverloaded(tpd.New(atp.typeConstructor), nme.CONSTRUCTOR, args, targs, atp)
