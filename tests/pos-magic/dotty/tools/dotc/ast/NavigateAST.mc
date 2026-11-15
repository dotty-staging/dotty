# package dotty.tools.dotc
# package ast
from core.Contexts import *
from core.Decorators import *
from core import StdNames
from util.Spans import *
from Trees import Closure, MemberDef, DefTree, WithLazyFields
from dotty.tools.dotc.core.Types import AnnotatedType
from dotty.tools.dotc.core.Types import ImportType
from dotty.tools.dotc.core.Types import Type

# TODO: Handle trees with mixed source files
object NavigateAST:
    """ Utility functions to go from typed to untyped ASTs"""
    def untypedPath(tree: tpd.Tree, exactMatch: Boolean = False)(using Context): List[Positioned] =
        """ The reverse path of untyped trees starting with a tree that closest matches
            `tree` and ending in the untyped tree at the root of the compilation unit
            specified by `ctx`.
            @param exactMatch    If `true`, the path must start with a node that exactly
                                 matches `tree`, or `Nil` is returned.
                                 If `false` the path might start with a node enclosing
                                 the logical position of `tree`.
            Note: A complication concerns member definitions. ValDefs and DefDefs
            have after desugaring a position that spans just the name of the symbol being
            defined and nothing else. So we look instead for an untyped tree approximating the
            envelope of the definition, and declare success if we find another DefTree.
        """
        match tree:
        case (tree: MemberDef[_]):
            match untypedPath(tree.span):
            case (last: DefTree[_]) :: _ as path: path
            case path if not exactMatch: path
            case _: Nil
        case _:
            match untypedPath(tree.span):
            case (last :: _ as path) if last.span == tree.span or not exactMatch: path
            case _: Nil

    def untypedPath(span: Span)(using Context): List[Positioned] =
        pathTo(span, List(ctx.compilationUnit.untpdTree))
    """ The reverse part of the untyped root of the compilation unit of `ctx` to
        the given `span`.
    """

    def pathTo(span: Span, `from`: List[Positioned], skipZeroExtent: Boolean = False)(using Context): List[Positioned] =
        """ The reverse path from any node in `from` to the node that closest encloses `span`,
            or `Nil` if no such path exists. If a non-empty path is returned it starts with
            the node closest enclosing `span` and ends with one of the nodes in `from`.

            @param skipZeroExtent  If true, skip over zero-extent nodes in the search. These nodes
                                   do not correspond to code the user wrote since their start and
                                   end point are the same, so this is useful when trying to reconcile
                                   nodes with source code.
        """
        def childPath(it: Iterator[Any], path: List[Positioned]): List[Positioned] =
            var bestFit: List[Positioned] := path
            while (it.hasNext):
                val path1 =
                    match it.next():
                    case (sel: untpd.Select) if isRecoveryTree(sel): path
                    case (sel: untpd.Ident) if isPatternRecoveryTree(sel): path
                    case (p: Positioned) if not p.isInstanceOf[Closure[?]]: singlePath(p, path)
                    case (m: untpd.Modifiers): childPath(m.productIterator, path)
                    case (xs: List[_]): childPath(xs.iterator, path)
                    case _: path

                if (path1 `ne` path) and ((bestFit `eq` path) or isBetterFit(bestFit, path1)): bestFit := path1
            bestFit

        def isBetterFit(currentBest: List[Positioned], candidate: List[Positioned]): Boolean =
            """When choosing better fit we compare spans. If candidate span has starting or ending point inside (exclusive)
               current best fit it is selected as new best fit. This means that same spans are failing the first predicate.

               In case when spans start and end at same offsets we prefer non synthethic one,
               and then one with better point (see isBetterPoint below).
            """
            if currentBest.isEmpty and candidate.nonEmpty: True
            else if currentBest.nonEmpty and candidate.nonEmpty:
                val bestSpan = currentBest.head.span
                val candidateSpan = candidate.head.span

                def isBetterPoint =
                    # Given two spans with same end points,
                    # we compare their points in relation to the point we are looking for (span.point)
                    # The candidate (candidateSpan.point) is better than what we have so far (bestSpan.point), when:
                    # 1) candidate is closer to target from the right
                    # 2) candidate is closer to target from the left

                    # 3) candidate is to on the left side of target, and best so far is on the right
                    span.point <= candidateSpan.point and candidateSpan.point < bestSpan.point or bestSpan.point < candidateSpan.point and candidateSpan.point <= span.point
                    or candidateSpan.point <= span.point and span.point < bestSpan.point

                bestSpan != candidateSpan and envelops(bestSpan, candidateSpan) or bestSpan.contains(candidateSpan) and bestSpan.isSynthetic and not candidateSpan.isSynthetic
                or candidateSpan.start == bestSpan.start and candidateSpan.end == bestSpan.end and isBetterPoint
            else: False

        def isRecoveryTree(sel: untpd.Select): Boolean =
            sel.span.isSynthetic
            and (sel.name == StdNames.nme.??? and sel.qualifier.symbol.name == StdNames.nme.Predef)

        def isPatternRecoveryTree(ident: untpd.Ident): Boolean =
            ident.span.isSynthetic and StdNames.nme.WILDCARD == ident.name

        def envelops(a: Span, b: Span): Boolean =
            not b.exists
            or a.exists and ((a.start < b.start and a.end >= b.end) or (a.start <= b.start and a.end > b.end))

        #[
         * Annotations trees are located in the Type
        ]#
        def unpackAnnotations(t: Type, path: List[Positioned]): List[Positioned] =
            match t:
            case (ann: AnnotatedType):
                unpackAnnotations(ann.parent, childPath(ann.annot.tree.productIterator, path))
            case (imp: ImportType): childPath(imp.expr.productIterator, path)
            case other: path

        def singlePath(p: Positioned, path: List[Positioned]): List[Positioned] =
            if (p.span.exists and not (skipZeroExtent and p.span.isZeroExtent) and p.span.contains(span)):
                # FIXME: We shouldn't be manually forcing trees here, we should replace
                # our usage of `productIterator` by something in `Positioned` that takes
                # care of low-level details like this for us.
                match p:
                case (p: WithLazyFields): p.forceFields()
                case _: ()

                val iterator =
                    match p:
                    case (defdef: DefTree[_]):
                        val mods = defdef.mods
                        val annotations = defdef.symbol.annotations.filter(_.tree.span.contains(span)).map(_.tree)
                        p.productIterator ++ annotations ++ mods.productIterator
                    case _: p.productIterator

                childPath(iterator, p :: path)
            else:
                match p:
                case (t: untpd.TypeTree): unpackAnnotations(t.typeOpt, path)
                case _: path

        childPath(`from`.iterator, Nil)
