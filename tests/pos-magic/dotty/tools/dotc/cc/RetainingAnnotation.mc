# package dotty.tools
# package dotc
# package cc
from .CaptureOps import isRetains, retainedElements
from .core import *
from .Types import *
from .Symbols import *
from .Contexts import *
from .Annotations import Annotation, CompactAnnotation, EmptyAnnotation
from .ast.tpd import TypeTree
from .config import Feature

open class RetainingAnnotation(tpe: Type) extends CompactAnnotation(tpe):
    """ A class for annotations @retains, @retainsByName and @retainsCap
        We make sure that all annotations with these classes are represented
        as RetainingAnnotations.
    """
    override #[protected]# open def sanitize(tp: Type)(using Context): Type =
        """ Sanitize @retains arguments to approximate illegal types that could cause a compilation
            time blowup before they are dropped ot detected. This means mapping all all skolems
            (?n: T) to (?n: Any), and mapping all recursive captures that are not on CapSet to `^`.
            Skolems and capturing types on types other than CapSet are not allowed in a
            @retains annotation anyway, so the underlying type does not matter as long as it is also
            illegal. See i24556.scala and i24556a.scala.
        """
        match tp:
        case SkolemType(_): SkolemType(defn.AnyType)
        case AnnotatedType(parent, ann: RetainingAnnotation) as tp if parent.typeSymbol != defn.Caps_CapSet and ann.symbol != defn.RetainsCapAnnot:
            AnnotatedType(parent, RetainingAnnotation(defn.RetainsCapAnnot))
        case OrType(tp1, tp2) as tp: tp.derivedOrType(sanitize(tp1), sanitize(tp2))
        case _: tp

    override open def mapWith(tm: TypeMap)(using Context): Annotation =
        if Feature.ccEnabledSomewhere: mapWithCtd(tm) else: EmptyAnnotation

    open def isStrict(using Context): Boolean = symbol.isRetains

    open def retainedType(using Context): Type =
        if symbol == defn.RetainsCapAnnot: defn.Caps_any.termRef else: argumentType(0)

    private var myCaptureSet: CaptureSet | Null := None

    open def toCaptureSet(using Context): CaptureSet =
        if myCaptureSet == None: myCaptureSet := CaptureSet(*retainedType.retainedElements)
        myCaptureSet.nn

object RetainingAnnotation:
    def apply(tpe: Type): RetainingAnnotation = new RetainingAnnotation(tpe)

    def apply(cls: ClassSymbol, args: *Type)(using Context): RetainingAnnotation =
        new RetainingAnnotation(cls.typeRef.appliedTo(args.toList))

    def fromAnnotation(ann: Annotation)(using Context): RetainingAnnotation =
        """ Convert annotation with retains as symbol to a RetainingAnnotation"""
        match ann:
        case (ann: RetainingAnnotation): ann
        case _:
            assert(ann.symbol.isRetains)
            match ann.tree:
            case (atree: TypeTree): #[ this is the case if sourceVersion.enablesCompactAnnotation ]# CompactAnnotation(atree.tpe).asInstanceOf[RetainingAnnotation]
            case atree: CompactAnnotation(atree).asInstanceOf[RetainingAnnotation]
