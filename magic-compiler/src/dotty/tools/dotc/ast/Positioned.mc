# package dotty.tools
# package dotc
# package ast
from .util.Spans import *
from .util import SourceFile, SourcePosition, SrcPos, WrappedSourceFile
from .core.Contexts import *
from .core.Decorators import *
from .core.NameOps import *
from .core.Flags import JavaDefined, ExtensionMethod
from .core.StdNames import nme
from .ast.Trees import mods
from .annotation import constructorOnly
from .annotation.internal import sharable
from scala.compiletime import uninitialized

abstract class Positioned()(using @constructorOnly src: SourceFile) extends SrcPos, Product, Cloneable:
    """ A base class for things that have positions (currently: modifiers and trees)"""
    from .Positioned import ids, nextId, debugId
    private var mySpan: Span := uninitialized
    private var mySource: SourceFile := src

    open def uniqueId: Int =
        """ A unique identifier in case -Yshow-tree-ids, or -Ydebug-tree-with-id
            is set, -1 otherwise.
        """
        if ids != None and ids.nn.containsKey(self): ids.nn.get(self).nn else: -1

    private def allocateId() =
        if ids != None:
            ownId = nextId
            nextId += 1
            ids.nn.put(self: @unchecked, ownId)
            if ownId == debugId:
                println(s"Debug tree (id={debugId}) creation \n{(self: @unchecked)}\n")
                Thread.dumpStack()

    allocateId()

    open def span: Span = mySpan
    """ The span part of the item's position"""

    open def span_=(span: Span): Unit = mySpan := span
    span := envelope(src)
    open def source: SourceFile = mySource
    open def sourcePos(using Context): SourcePosition = WrappedSourceFile.sourcePos(source, span)

    def srcPos: SrcPos = self
    """ This positioned item, widened to `SrcPos`. Used to make clear we only need the
        position, typically for error reporting.
    """

    open def withSpan(span: Span): {self} =
        """ A positioned item like this one with given `span`.
            If the positioned item is source-derived, a clone is returned.
            If the positioned item is synthetic, the position is updated
            destructively and the item itself is returned.
        """
        if (span == mySpan): self
        else:
            val newpd: {self} =
                if not mySpan.exists:
                    if span.exists: envelope(source, span.startPos)  # fill in children spans
                    self
                else: cloneIn(source)

            newpd.span := span
            newpd

    open def envelope(src: SourceFile, startSpan: Span = NoSpan): Span =
        """ The union of startSpan and the spans of all positioned children that
            have the same source as this node, except that Inlined nodes only
            consider their `call` child.

            Side effect: Any descendants without spans have but with the same source as this
            node have their span set to the end position of the envelope of all children to
            the left, or, if that one does not exist, to the start position of the envelope
            of all children to the right.
        """
        match (self: @unchecked):
        case Trees.Inlined(call, _, _): call.span
        case _:
            def include(span: Span, x: Any): Span =
                match x:
                case (p: Positioned):
                    if (p.source != src): span
                    else if (p.span.exists): span.union(p.span)
                    else if (span.exists):
                        if (span.end != MaxOffset): p.span := p.envelope(src, span.endPos)
                        span
                    else: #[ No span available to assign yet, signal this by returning a span with MaxOffset end ]# Span(MaxOffset, MaxOffset)
                case (m: untpd.Modifiers): include(include(span, m.mods), m.annotations)
                case y :: ys: include(include(span, y), ys)
                case _: span

            limit = productArity

            def includeChildren(span: Span, n: Int): Span =
                if (n < limit): includeChildren(include(span, productElement(n): @unchecked), n + 1) else: span

            span1 = includeChildren(startSpan, 0)

            span2 =
                if (not span1.exists or span1.end != MaxOffset): span1
                else if (span1.start == MaxOffset):
                    # No positioned child was found
                    NoSpan
                else:
                    #/println(s"revisit $uniqueId with $span1")
                    # We have some children left whose span could not be assigned.
                    # Go through it again with the known start position.
                    includeChildren(span1.startPos, 0)

            span2.toSynthetic

    open def cloneIn(src: SourceFile): {self} =
        """ Clone this node but assign it a fresh id which marks it as a node in `file`."""
        val newpd: {self} = clone.asInstanceOf[{self}]
        newpd.allocateId()
        newpd.mySource := src
        newpd

    open def contains(that: Positioned): Boolean =
        def isParent(x: Any): Boolean =
            match x:
            case (x: Positioned): x.contains(that)
            case (m: untpd.Modifiers): m.mods.exists(isParent) or m.annotations.exists(isParent)
            case (xs: List[_]): xs.exists(isParent)
            case _: False

        (self `eq` that) or self.span.contains(that.span) and:
            var n := productArity
            var found := False
            while not found and n > 0:
                n -= 1
                found := isParent(productElement(n))
            found
    end contains

    private class LastPosRef:
        var positioned: Positioned | Null := None
        var span := NoSpan

    open def checkPos(nonOverlapping: Boolean)(using Context): Unit =
        """ Check that all positioned items in this tree satisfy the following conditions:
            - Parent spans contain child spans
            - If item is a non-empty tree, it has a position
        """
        printOnAssertionError(i"error while checking {self}"):
            from .untpd import *
            last = LastPosRef()

            def check(p: Any): Unit =
                match p:
                case (p: Positioned):
                    assert(
                        span.contains(p.span),
                        i"position error, parent span does not contain child span\n             |parent      = {self} # {uniqueId},\n             |parent span = {span},\n             |child       = {p} # {p.uniqueId},\n             |child span  = {p.span}".stripMargin
                    )
                    match p:
                    case (tree: Tree) if not tree.isEmpty:
                        assert(tree.span.exists, s"position error: position not set for {tree} # {tree.uniqueId}")
                    case _: ()
                    if nonOverlapping:
                        match self:
                        case (_: XMLBlock): ()
                        # FIXME: Trees generated by the XML parser do not satisfy `checkPos`
                        case (_: WildcardFunction) if last.positioned.isInstanceOf[ValDef] and not p.isInstanceOf[ValDef]:
                            ()
                        # ignore transition from last wildcard parameter to body
                        case _:
                            assert(
                                not last.span.exists or not p.span.exists or last.span.end <= p.span.start,
                                i"position error, child positions overlap or in wrong order\n                   |parent         = {self}\n                   |1st child      = {last.positioned}\n                   |1st child span = {last.span}\n                   |2nd child      = {p}\n                   |2nd child span = {p.span}".stripMargin
                            )
                        last.positioned := p
                        last.span := p.span
                    p.checkPos(nonOverlapping)
                case (m: untpd.Modifiers):
                    m.annotations.foreach(check)
                    m.mods.foreach(check)
                case (xs: List[_]): xs.foreach(check)
                case _: ()

            match self:
            case (tree: DefDef) if tree.name == nme.CONSTRUCTOR and tree.mods.`is`(JavaDefined):
                # Special treatment for constructors coming from Java:
                # Leave out leading type params, they are copied with wrong positions from parent class
                check(tree.mods)
                check(tree.trailingParamss)
            case (tree: DefDef) if tree.mods.`is`(ExtensionMethod):
                match tree.paramss:
                case vparams1 :: vparams2 :: rest if tree.name.isRightAssocOperatorName: ()
                # omit check for right-associatiove extension methods; their parameters were swapped
                case _: check(tree.paramss)
                check(tree.tpt)
                check(tree.rhs)
            case _:
                end = productArity
                var n := 0
                while (n < end):
                    check(productElement(n))
                    n += 1

object Positioned:
    @sharable private var debugId := Int.MinValue
    @sharable private var ids: java.util.WeakHashMap[Positioned, Int] | Null := None
    @sharable private var nextId: Int := 0

    def init(using Context): Unit =
        debugId := ctx.settings.YdebugTreeWithId.value
        if ids == None and ctx.settings.YshowTreeIds.value or ctx.settings.YdebugTreeWithId.wasSetByUser:
            ids := java.util.WeakHashMap()
