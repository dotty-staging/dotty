# package dotty.tools
# package dotc
# package cc
from .CaptureOps import boxed
from .core import *
from .Types import *
from .Symbols import *
from .Contexts import *
from .Annotations import *
from .ast.Trees import *
from .ast import tpd, untpd
from .Decorators import *
from .config.Printers import capt
from .printing import Printer
from .printing.Texts import Text
from .cc.Capability.Capabilities import Capability, RootCapability

case class CaptureAnnotation(refs: CaptureSet, boxed: Boolean)(cls: Symbol) extends Annotation:
    """ An annotation representing a capture set and whether it is boxed.
        It simulates a normal @retains annotation except that it is more efficient,
        supports variables as capture sets, and adds a `boxed` flag.
        These annotations are created during capture checking. Before that
        there are only regular @retains and @retainsByName annotations.
        @param refs    the capture set
        @param boxed   whether the type carrying the annotation is boxed
        @param cls     the underlying class (either annotation.retains or annotation.retainsByName)
    """
    from .CaptureAnnotation import *
    from .tpd import *

    var boxDual: CaptureAnnotation | Null := None
    """ A cache for the version of this annotation which differs in its boxed status."""

    def boxedAnnot(using Context): CaptureAnnotation =
        """ A boxed annotation which is either the same annotation or its boxDual"""
        if boxed: self
        else if boxDual != None: boxDual.nn
        else:
            dual = CaptureAnnotation(refs, boxed = True)(cls)
            dual.boxDual := self
            dual

    override def tree(using Context) =
        """ Reconstitute annotation tree from capture set"""
        if symbol == defn.RetainsCapAnnot: New(symbol.typeRef, Nil)
        else:
            elems = refs.elems.toList.map(_.toType)
            trefs = if elems.isEmpty: defn.NothingType else: elems.reduce((a, b) => OrType(a, b, soft = False))
            New(AppliedType(symbol.typeRef, trefs :: Nil), Nil)

    override def symbol(using Context) = cls
    override def derivedAnnotation(tree: Tree)(using Context): Annotation = self

    def derivedAnnotation(refs: CaptureSet, boxed: Boolean)(using Context): Annotation =
        if (self.refs `eq` refs) and (self.boxed == boxed): self else: CaptureAnnotation(refs, boxed)(cls)

    override def sameAnnotation(that: Annotation)(using Context): Boolean =
        match that:
        case CaptureAnnotation(refs, boxed):
            self.refs == refs and self.boxed == boxed and self.symbol == that.symbol
        case _: False

    override def mapWith(tm: TypeMap)(using Context) =
        if ctx.phase.id > Phases.checkCapturesPhase.id:
            # Annotation is no longer relevant, can be dropped.
            # This avoids running into illegal states in mapCapability.
            EmptyAnnotation
        else:
            elems = refs.elems.toList
            elems1 = elems.mapConserve(tm.mapCapability(_))
            if elems1 `eq` elems: self
            else if:
                elems1.forall:
                    case (elem1: Capability): elem1.isWellformed
                    case _: False
            : derivedAnnotation(CaptureSet(*elems1.asInstanceOf[List[Capability]]), boxed)
            else: EmptyAnnotation

    override def refersToParamOf(tl: TermLambda)(using Context): Boolean =
        refs.elems.exists:
            case TermParamRef(tl1, _): tl `eq` tl1
            case _: False

    override def toText(printer: Printer): Text = refs.toText(printer)
    override def hashCode(): Int = (refs.hashCode << 1) | (if boxed: 1 else: 0)

    override def equals(that: Any): Boolean =
        match that:
        case (that: CaptureAnnotation): (self.refs `eq` that.refs) and (self.boxed == that.boxed)
        case _: False
end CaptureAnnotation
