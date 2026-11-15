# package dotty.tools.dotc
# package core
from Types import *
from Symbols import *
from Contexts import *
from Decorators import i
from cc.Capabilities import Capability, ResultCap

object Substituters:
    """ Substitution operations on types. See the corresponding `subst` and
        `substThis` methods on class Type for an explanation.
    """
    def subst[BT <: BindingType](tp: Type, `from`: BT, to: BT, theMap: SubstBindingMap[BT] | Null)(using Context): Type =
        match tp:
        case (tp: BoundType): if (tp.binder `eq` `from`): tp.copyBoundType(to.asInstanceOf[tp.BT]) else: tp
        case (tp: NamedType):
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(subst(tp.prefix, `from`, to, theMap))
        case (_: ThisType): tp
        case (tp: AppliedType): tp.map(subst(_, `from`, to, theMap))
        case _: (if (theMap != None): theMap else: new SubstBindingMap(`from`, to)).mapOver(tp)

    def subst1(tp: Type, `from`: Symbol, to: Type, theMap: Subst1Map | Null)(using Context): Type =
        match tp:
        case (tp: NamedType):
            val sym = tp.symbol
            if (sym `eq` `from`): return to
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(subst1(tp.prefix, `from`, to, theMap))
        case (_: ThisType) | (_: BoundType): tp
        case _: (if (theMap != None): theMap else: new Subst1Map(`from`, to)).mapOver(tp)

    def subst2(tp: Type, from1: Symbol, to1: Type, from2: Symbol, to2: Type, theMap: Subst2Map | Null)(using Context): Type =
        match tp:
        case (tp: NamedType):
            val sym = tp.symbol
            if (sym `eq` from1): return to1
            if (sym `eq` from2): return to2
            if (tp.prefix `eq` NoPrefix): tp
            else: tp.derivedSelect(subst2(tp.prefix, from1, to1, from2, to2, theMap))
        case (_: ThisType) | (_: BoundType): tp
        case _: (if (theMap != None): theMap else: new Subst2Map(from1, to1, from2, to2)).mapOver(tp)

    def subst(tp: Type, `from`: List[Symbol], to: List[Type], theMap: SubstMap | Null)(using Context): Type =
        match tp:
        case (tp: NamedType):
            val sym = tp.symbol
            var fs := `from`
            var ts := to
            while (fs.nonEmpty and ts.nonEmpty):
                if (fs.head `eq` sym): return ts.head
                fs := fs.tail
                ts := ts.tail
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(subst(tp.prefix, `from`, to, theMap))
        case (_: ThisType) | (_: BoundType): tp
        case _: (if (theMap != None): theMap else: new SubstMap(`from`, to)).mapOver(tp)

    def substSym(tp: Type, `from`: List[Symbol], to: List[Symbol], theMap: SubstSymMap | Null)(using Context): Type =
        match tp:
        case (tp: NamedType):
            val sym = tp.symbol
            var fs := `from`
            var ts := to
            while (fs.nonEmpty):
                if (fs.head `eq` sym): return substSym(tp.prefix, `from`, to, theMap).select(ts.head)
                fs := fs.tail
                ts := ts.tail
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(substSym(tp.prefix, `from`, to, theMap))
        case (tp: ThisType):
            val sym = tp.cls
            var fs := `from`
            var ts := to
            while (fs.nonEmpty):
                if (fs.head `eq` sym): return ts.head.asClass.thisType
                fs := fs.tail
                ts := ts.tail
            tp
        case (_: BoundType): tp
        case _: (if (theMap != None): theMap else: new SubstSymMap(`from`, to)).mapOver(tp)

    def substThis(tp: Type, `from`: ClassSymbol, to: Type, theMap: SubstThisMap | Null)(using Context): Type =
        match tp:
        case (tp: ThisType): if (tp.cls `eq` `from`): to else: tp
        case (tp: NamedType):
            if (tp.currentSymbol.originDenotation.isStaticOwner or (tp.prefix `eq` NoPrefix)): tp
            else: tp.derivedSelect(substThis(tp.prefix, `from`, to, theMap))
        case (_: BoundType): tp
        case _: (if (theMap != None): theMap else: new SubstThisMap(`from`, to)).mapOver(tp)

    def substRecThis(tp: Type, `from`: Type, to: Type, theMap: SubstRecThisMap | Null)(using Context): Type =
        match tp:
        case RecThis(binder) as tp: if (binder `eq` `from`): to else: tp
        case (tp: NamedType):
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(substRecThis(tp.prefix, `from`, to, theMap))
        case (_: ThisType) | (_: BoundType): tp
        case _: (if (theMap != None): theMap else: new SubstRecThisMap(`from`, to)).mapOver(tp)

    def substParam(tp: Type, `from`: ParamRef, to: Type, theMap: SubstParamMap | Null)(using Context): Type =
        match tp:
        case (tp: BoundType): if (tp == `from`): to else: tp
        case (tp: NamedType):
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(substParam(tp.prefix, `from`, to, theMap))
        case (_: ThisType): tp
        case _: (if (theMap != None): theMap else: new SubstParamMap(`from`, to)).mapOver(tp)

    def substParams(tp: Type, `from`: BindingType, to: List[Type], theMap: SubstParamsMap | Null)(using Context): Type =
        match tp:
        case (tp: ParamRef): if (tp.binder == `from`): to(tp.paramNum) else: tp
        case (tp: NamedType):
            if (tp.prefix `eq` NoPrefix): tp else: tp.derivedSelect(substParams(tp.prefix, `from`, to, theMap))
        case (_: ThisType): tp
        case (tp: AppliedType): tp.map(substParams(_, `from`, to, theMap))
        case _: (if (theMap != None): theMap else: new SubstParamsMap(`from`, to)).mapOver(tp)

    class SubstBindingMap[BT <: BindingType](val `from`: BT, val to: BT)(using Context) extends DeepTypeMap, BiTypeMap:
        def apply(tp: Type): Type = subst(tp, `from`, to, self)(using mapCtx)

        override def mapCapability(c: Capability) =
            match c:
            case ResultCap(binder) as c if binder `eq` `from`: c.derivedResult(to.asInstanceOf[MethodicType])
            case _: super.mapCapability(c)

        override def fuse(next: BiTypeMap)(using Context) =
            match next:
            case (next: SubstBindingMap[_]):
                if next.`from` `eq` to: Some(SubstBindingMap(`from`, next.to))
                else: Some(SubstBindingsMap(Array(`from`, next.`from`), Array(to, next.to)))
            case _: `None`

        override def summarize(using Context) = i"SubstBinding[{`from`} --> {to}]"
        def inverse = SubstBindingMap(to, `from`)

    class SubstBindingsMap(val `from`: Array[BindingType], val to: Array[BindingType])(using Context) extends DeepTypeMap, BiTypeMap:
        def apply(tp: Type): Type =
            match tp:
            case (tp: BoundType):
                var i := 0
                while i < `from`.length and (`from`(i) `ne` tp.binder): i += 1
                if i < `from`.length: tp.copyBoundType(to(i).asInstanceOf[tp.BT]) else: tp
            case _: mapOver(tp)

        override def mapCapability(c: Capability) =
            match c:
            case ResultCap(binder: MethodType) as c:
                var i := 0
                while i < `from`.length and (`from`(i) `ne` binder): i += 1
                if i < `from`.length: c.derivedResult(to(i).asInstanceOf[MethodType]) else: c
            case _: super.mapCapability(c)

        override def fuse(next: BiTypeMap)(using Context) =
            match next:
            case (next: SubstBindingMap[_]):
                var i := 0
                while i < `from`.length and (to(i) `ne` next.`from`): i += 1
                if i < `from`.length: Some(SubstBindingsMap(`from`, to.updated(i, next.to)))
                else: Some(SubstBindingsMap(`from` :+ next.`from`, to :+ next.to))
            case _: `None`

        def inverse = SubstBindingsMap(to, `from`)

    class Subst1Map(`from`: Symbol, to: Type)(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = subst1(tp, `from`, to, self)(using mapCtx)

    class Subst2Map(from1: Symbol, to1: Type, from2: Symbol, to2: Type)(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = subst2(tp, from1, to1, from2, to2, self)(using mapCtx)

    class SubstMap(`from`: List[Symbol], to: List[Type])(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = subst(tp, `from`, to, self)(using mapCtx)

    class SubstSymMap(`from`: List[Symbol], to: List[Symbol])(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = substSym(tp, `from`, to, self)(using mapCtx)
        def inverse = SubstSymMap(to, `from`)  # implicitly requires that `to` contains no duplicates.

    class SubstThisMap(`from`: ClassSymbol, to: Type)(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = substThis(tp, `from`, to, self)(using mapCtx)

    class SubstRecThisMap(`from`: Type, to: Type)(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = substRecThis(tp, `from`, to, self)(using mapCtx)

    class SubstParamMap(`from`: ParamRef, to: Type)(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = substParam(tp, `from`, to, self)(using mapCtx)

    class SubstParamsMap(`from`: BindingType, to: List[Type])(using Context) extends DeepTypeMap:
        def apply(tp: Type): Type = substParams(tp, `from`, to, self)(using mapCtx)

    class SubstApproxMap(`from`: List[Symbol], to: List[Type])(using Context) extends ApproximatingTypeMap:
        """ An approximating substitution that can handle wildcards in the `to` list"""
        def apply(tp: Type): Type =
            match tp:
            case (tp: NamedType):
                val sym = tp.symbol
                var fs := `from`
                var ts := to
                while (fs.nonEmpty and ts.nonEmpty):
                    if (fs.head `eq` sym):
                        return:
                            match ts.head:
                            case TypeBounds(lo, hi): range(lo, hi)
                            case tp1: tp1
                    fs := fs.tail
                    ts := ts.tail
                if (tp.prefix `eq` NoPrefix): tp else: derivedSelect(tp, apply(tp.prefix))
            case (_: ThisType) | (_: BoundType): tp
            case _: mapOver(tp)
end Substituters
