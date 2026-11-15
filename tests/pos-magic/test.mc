def substVsymRefs(t: tpd.Tree, termRefMap: TermRef => Type, identMap: Ident => tpd.Tree): tpd.Tree =
    new TreeTypeMap(
        typeMap = new TypeMap:
            def apply(tp: Type): Type =
                match tp:
                case (ref: TermRef) if vsymMap.contains(ref.symbol): termRefMap(ref)
                case _: mapOver(tp)
        , treeMap = local:
            case (id: Ident) if vsymMap.contains(id.symbol): identMap(id)
            case tree: tree
    )(t)
