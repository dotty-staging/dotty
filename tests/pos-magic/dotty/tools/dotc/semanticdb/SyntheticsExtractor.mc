# package dotty.tools.dotc.semanticdb
from .dotty.tools.dotc.ast.tpd import *
from .dotty.tools.dotc.ast.tpd import Tree
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.StdNames import nme
from .dotty.tools.dotc.core import NameKinds
from .dotty.tools.dotc import semanticdb as s

private[semanticdb] open class SyntheticsExtractor:
    from .Scala3 import *, witness *
    open val visited = collection.mutable.Set.empty[Tree]

    open def tryFindSynthetic(tree: Tree)(using Context, SemanticSymbolBuilder, TypeOps): Option[s.Synthetic] =
        extension (synth: s.Synthetic) def toOpt: Some[s.Synthetic] = Some(synth)

        forSynthetic =  # not yet supported (for synthetics)
            match tree:
            case (tree: Apply) if isForSynthetic(tree): True
            case (tree: TypeApply) if isForSynthetic(tree): True
            case _: False

        if visited.contains(tree) or forSynthetic: `None`
        else:
            match tree:
            case (tree: TypeApply) if:
                tree.span.isSynthetic and tree.args.forall(arg => not arg.symbol.isDefinedInSource) and not tree.span.isZeroExtent and:
                    match tree.fun:
                    # for `Bar[Int]` of `class Foo extends Bar[Int]`
                    # we'll have `TypeTree(Select(New(AppliedTypeTree(...))), List(Int))`
                    # in this case, don't register `*[Int]` to synthetics as we already have `[Int]` in source.
                    case Select(New(AppliedTypeTree(_, _)), _): False
                    # for `new SomeJavaClass[Int]()`
                    # there will be a synthesized default getter
                    # in addition to the source derived one.
                    case Select(_, name) if name.`is`(NameKinds.DefaultGetterName): False
                    case Select(fun, _) if fun.symbol.name.isDynamic: False
                    case _: True
            :
                visited.add(tree)

                fnTree =
                    match tree.fun:
                    # Something like `List.apply[Int](1,2,3)`
                    case Select(qual, _) as select if isSyntheticName(select):
                        s.Tree.SelectTree(s.Tree.OriginalTree(range(qual.span, tree.source)), Some(select.toSemanticId))
                    case _: s.Tree.OriginalTree(range(tree.fun.span, tree.source))

                targs = tree.args.map(targ => targ.tpe.toSemanticType(targ.symbol)(using LinkMode.SymlinkChildren))
                s.Synthetic(range(tree.span, tree.source), s.Tree.TypeApplyTree(fnTree, targs)).toOpt
            case (tree: Apply) if tree.args.nonEmpty and tree.args.forall(arg => arg.symbol.isOneOf(GivenOrImplicit) and arg.span.isSynthetic):
                s.Synthetic(range(tree.span, tree.source), s.Tree.ApplyTree(tree.fun.toSemanticOriginal, tree.args.map(_.toSemanticTree), SymbolInformation.Property.GIVEN.value)).toOpt
            case (tree: Apply) if tree.fun.symbol.`is`(Implicit) or (tree.fun.symbol.name == nme.apply and tree.fun.span.isSynthetic):
                pos = range(tree.span, tree.source)
                s.Synthetic(pos, s.Tree.ApplyTree(tree.fun.toSemanticTree, arguments = List(s.Tree.OriginalTree(pos)))).toOpt
            case _: `None`

    private witness object TreeOps extends AnyRef:
        extension (tree: Tree):
            def toSemanticTree(using Context, SemanticSymbolBuilder, TypeOps): s.Tree =
                match tree:
                case (tree: Apply):
                    s.Tree.ApplyTree(tree.fun.toSemanticQualifierTree, tree.args.map(_.toSemanticTree))
                case (tree: TypeApply):
                    s.Tree.TypeApplyTree(
                        tree.fun.toSemanticQualifierTree,
                        tree.args.map(targ => targ.tpe.toSemanticType(targ.symbol)(using LinkMode.SymlinkChildren))
                    )
                case (tree: Ident): tree.toSemanticId
                case (tree: Select): tree.toSemanticId
                case _: s.Tree.defaultInstance

            def toSemanticQualifierTree(using Context, SemanticSymbolBuilder): s.Tree =
                match tree:
                case Select(qual, _) as sel if sel.symbol.owner != qual.symbol:
                    s.Tree.SelectTree(qual.toSemanticId, Some(sel.toSemanticId))
                case fun: fun.toSemanticId

            def toSemanticId(using Context, SemanticSymbolBuilder) = s.Tree.IdTree(tree.symbol.symbolName)
            def toSemanticOriginal(using Context) = s.Tree.OriginalTree(range(tree.span, tree.source))
    end TreeOps

    private def isForSynthetic(tree: Tree): Boolean =
        def isForComprehensionSyntheticName(select: Select): Boolean =
            select.span.toSynthetic == select.qualifier.span.toSynthetic
            and (select.name == nme.map or select.name == nme.flatMap or select.name == nme.withFilter or select.name == nme.foreach)

        match tree:
        case Apply(fun, _): isForSynthetic(fun)
        case TypeApply(fun, _): isForSynthetic(fun)
        case (select: Select): isForComprehensionSyntheticName(select)
        case _: False

    private def isSyntheticName(select: Select): Boolean =
        select.span.toSynthetic == select.qualifier.span.toSynthetic
        and (select.name == nme.apply or select.name == nme.update or select.name == nme.foreach or select.name == nme.withFilter or select.name == nme.flatMap or select.name == nme.map or select.name == nme.unapplySeq or select.name == nme.unapply)
end SyntheticsExtractor
