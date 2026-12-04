# package dotty.tools
# package dotc
# package parsing
# package xml
from scala.compiletime import uninitialized
from scala.collection import mutable
from .core import *
from .Decorators import *
from .Flags import Mutable
from .Names import *
from .StdNames import *
from .ast.Trees import *
from .ast import tpd, untpd
from .Symbols import *
from .Contexts import *
from .util.Spans import *
from .Parsers import Parser

open class SymbolicXMLBuilder(parser: Parser, preserveWS: Boolean)(using Context):
    """ This class builds instance of `Tree` that represent XML.

        Note from martin: This needs to have its position info reworked. I don't
        understand exactly what's done here. To make validation pass, I set many
        positions to be transparent. Not sure this is a good idea for navigating
        XML trees in the IDE but it's the best I can do right now. If someone
        who understands this part better wants to give it a shot, please do!

        @author  Burak Emir
        @version 1.0
    """
    from .Constants import Constant
    from .untpd import *
    from .parser import atSpan
    private[parsing] var isPattern: Boolean := uninitialized

    private object xmltypes extends ScalaTypeNames:
        val _Comment: TypeName = "Comment".N
        val _Elem: TypeName = "Elem".N
        val _EntityRef: TypeName = "EntityRef".N
        val _Group: TypeName = "Group".N
        val _MetaData: TypeName = "MetaData".N
        val _NamespaceBinding: TypeName = "NamespaceBinding".N
        val _NodeBuffer: TypeName = "NodeBuffer".N
        val _PrefixedAttribute: TypeName = "PrefixedAttribute".N
        val _ProcInstr: TypeName = "ProcInstr".N
        val _Text: TypeName = "Text".N
        val _Unparsed: TypeName = "Unparsed".N
        val _UnprefixedAttribute: TypeName = "UnprefixedAttribute".N

    private object xmlterms extends ScalaTermNames:
        val _Null: TermName = "Null".N
        val __Elem: TermName = "Elem".N
        val __Text: TermName = "Text".N
        val _TopScope: TermName = "TopScope".N
        val _buf: TermName = "$buf".N
        val _md: TermName = "$md".N
        val _plus: TermName = "&+".N
        val _tmpscope: TermName = "$tmpscope".N
        val _xml: TermName = "xml".N
        val _toVector: TermName = "toVector".N

    from .xmltypes import _Comment, _Elem, _EntityRef, _Group, _MetaData, _NamespaceBinding, _NodeBuffer, _PrefixedAttribute, _ProcInstr, _Text, _Unparsed, _UnprefixedAttribute
    from .xmlterms import _Null, __Elem, __Text, _TopScope, _buf, _md, _plus, _scope, _tmpscope, _xml, _toVector
    # convenience methods
    private def LL[A](x: *A): List[List[A]] = List(x.toList)
    private def const(x: String): Tree = Literal(Constant(x))

    private def nullAsString: Tree =
        lit = Literal(Constant(None))
        if ctx.explicitNulls: TypeApply(Select(lit, nme.asInstanceOf_), TypeTree(defn.StringType) :: Nil)
        else: lit

    private def wild = Ident(nme.WILDCARD)
    private def wildStar = Ident(tpnme.WILDCARD_STAR)
    private def _scala(name: Name) = scalaDot(name)
    private def _scala_xml(name: Name) = Select(_scala(_xml), name)
    private def _scala_xml_Comment = _scala_xml(_Comment)
    private def _scala_xml_Elem = _scala_xml(_Elem)
    private def _scala_xml_EntityRef = _scala_xml(_EntityRef)
    private def _scala_xml_Group = _scala_xml(_Group)
    private def _scala_xml_MetaData = _scala_xml(_MetaData)
    private def _scala_xml_NamespaceBinding = _scala_xml(_NamespaceBinding)
    private def _scala_xml_NodeBuffer = _scala_xml(_NodeBuffer)
    private def _scala_xml_Null = _scala_xml(_Null)
    private def _scala_xml_PrefixedAttribute = _scala_xml(_PrefixedAttribute)
    private def _scala_xml_ProcInstr = _scala_xml(_ProcInstr)
    private def _scala_xml_Text = _scala_xml(_Text)
    private def _scala_xml_TopScope = _scala_xml(_TopScope)
    private def _scala_xml_Unparsed = _scala_xml(_Unparsed)
    private def _scala_xml_UnprefixedAttribute = _scala_xml(_UnprefixedAttribute)
    private def _scala_xml__Elem = _scala_xml(__Elem)
    private def _scala_xml__Text = _scala_xml(__Text)

    #[protected]# open def mkXML(span: Span, isPattern: Boolean, pre: Tree, label: Tree, attrs: Tree, scope: Tree, empty: Boolean, children: collection.Seq[Tree]): Tree =
        " Wildly wrong documentation deleted in favor of \"self-documenting code.\""
        def starArgs =
            if (children.isEmpty): Nil else: List(Typed(makeXMLseq(span, children, toVector = True), wildStar))

        def pat = Apply(_scala_xml__Elem, List(pre, label, wild, wild) ::: convertToTextPat(children))

        def nonpat =
            New(
                _scala_xml_Elem,
                List(List(pre, label, attrs, scope, if (empty): Literal(Constant(True)) else: Literal(Constant(False))) ::: starArgs)
            )

        atSpan(span)(if (isPattern): pat else: nonpat)

    def entityRef(span: Span, n: String): Tree = atSpan(span)(New(_scala_xml_EntityRef, LL(const(n))))

    # create scala.xml.Text here <: scala.xml.Node
    def text(span: Span, txt: String): Tree =
        atSpan(span)(if (isPattern): makeTextPat(const(txt)) else: makeText1(const(txt)))

    open def makeTextPat(txt: Tree): Apply = Apply(_scala_xml__Text, List(txt))
    open def makeText1(txt: Tree): Tree = New(_scala_xml_Text, LL(txt))
    open def comment(span: Span, text: String): Tree = atSpan(span)(Comment(const(text)))
    open def charData(span: Span, txt: String): Tree = atSpan(span)(makeText1(const(txt)))

    open def procInstr(span: Span, target: String, txt: String): Tree =
        atSpan(span)(ProcInstr(const(target), const(txt)))

    #[protected]# open def Comment(txt: Tree): Tree = New(_scala_xml_Comment, LL(txt))

    #[protected]# open def ProcInstr(target: Tree, txt: Tree): Tree =
        New(_scala_xml_ProcInstr, LL(target, txt))

    open def makeXMLpat(span: Span, n: String, args: collection.Seq[Tree]): Tree =
        """ @todo: attributes"""
        val (prepat, labpat) =
            match splitPrefix(n):
            case (Some(pre), rest): (const(pre), const(rest))
            case _: (wild, const(n))
        mkXML(span, True, prepat, labpat, _scala_xml_Null, _scala_xml_TopScope, False, args)

    #[protected]# open def convertToTextPat(t: Tree): Tree =
        match t:
        case (_: Literal): makeTextPat(t)
        case _: t

    #[protected]# open def convertToTextPat(buf: collection.Seq[Tree]): List[Tree] =
        (buf `map` convertToTextPat).toList

    open def parseAttribute(span: Span, s: String): Tree =
        ts = Utility.parseAttributeValue(s, text(span, _), entityRef(span, _))
        match ts:
        case Nil: TypedSplice(tpd.ref(defn.NilModule).withSpan(span))
        case t :: Nil: t
        case _: makeXMLseq(span, ts, toVector = True)

    open def isEmptyText(t: Tree): Boolean =
        match t:
        case Literal(Constant("")): True
        case _: False

    open def makeXMLseq(span: Span, args: collection.Seq[Tree], toVector: Boolean): Block =
        """ could optimize if args.length == 0, args.length == 1 AND args(0) is <: Node."""
        buffer = ValDef(_buf, TypeTree(), New(_scala_xml_NodeBuffer, ListOfNil))
        applies = args `filterNot` isEmptyText `map` (t => Apply(Select(Ident(_buf), _plus), List(t)))
        res = if (toVector): Select(Ident(_buf), _toVector) else: Ident(_buf)
        atSpan(span)(new XMLBlock(buffer :: applies.toList, res))

    open def splitPrefix(name: String): (Option[String], String) =
        """ Returns (Some(prefix) | None, rest) based on position of ':'"""
        match name.splitWhere(_ == c':', doDropIndex = True):
        case Some((pre, rest)): (Some(pre), rest)
        case _: (`None`, name)

    open def group(span: Span, args: collection.Seq[Tree]): Tree =
        """ Various node constructions."""
        atSpan(span)(New(_scala_xml_Group, LL(makeXMLseq(span, args, toVector = True))))

    open def unparsed(span: Span, str: String): Tree =
        atSpan(span)(New(_scala_xml_Unparsed, LL(const(str))))

    open def element(span: Span, qname: String, attrMap: mutable.Map[String, Tree], empty: Boolean, args: collection.Seq[Tree]): Tree =
        def handleNamespaceBinding(pre: Tree, z: String): Tree =
            def mkAssign(t: Tree): Tree =
                Assign(Ident(_tmpscope), New(_scala_xml_NamespaceBinding, LL(pre, t, Ident(_tmpscope))))

            uri1 =
                match attrMap(z):
                case Apply(_, List(Literal(Constant(_)) as uri)): mkAssign(uri)
                case Select(_, nme.Nil): mkAssign(nullAsString)  # allow for xmlns="" -- bug #1626
                case x: mkAssign(x)

            attrMap -= z
            uri1

        val namespaces: List[Tree] =
            """ Extract all the namespaces from the attribute map."""
            attrMap.keys.toList.traverse: z =>
                if z.startsWith("xmlns"):
                    yield:
                        ns =
                            match splitPrefix(z):
                            case (Some(_), rest): const(rest)
                            case _: nullAsString

                        handleNamespaceBinding(ns, z)

        val (pre, newlabel) =
            match splitPrefix(qname):
            case (Some(p), x): (const(p), x)
            case (`None`, x): (nullAsString, x)

        def mkAttributeTree(pre: String | Null, key: String, value: Tree) =
            atSpan(span.toSynthetic):
                # XXX this is where we'd like to put Select(value, nme.toString_) for #1787
                # after we resolve the Some(foo) situation.
                baseArgs = List(const(key), value, Ident(_md))
                val (clazz, attrArgs) =
                    if (pre == None): (_scala_xml_UnprefixedAttribute, baseArgs)
                    else: (_scala_xml_PrefixedAttribute, const(pre) :: baseArgs)
                Assign(Ident(_md), New(clazz, LL(*attrArgs)))

        def handlePrefixedAttribute(pre: String, key: String, value: Tree) =
            mkAttributeTree(pre, key, value)

        def handleUnprefixedAttribute(key: String, value: Tree) = mkAttributeTree(None, key, value)

        val attributes: List[Tree] =
            attrMap.toList.reverse.traverse:
                case (k, v):
                    yield:
                        match splitPrefix(k):
                        case (Some(pre), rest): handlePrefixedAttribute(pre, rest, v)
                        case _: handleUnprefixedAttribute(k, v)

        lazy val scopeDef = ValDef(_scope, _scala_xml_NamespaceBinding, Ident(_tmpscope))

        lazy val tmpScopeDef =
            ValDef(_tmpscope, _scala_xml_NamespaceBinding, Ident(_scope)).withFlags(Mutable)

        lazy val metadataDef = ValDef(_md, _scala_xml_MetaData, _scala_xml_Null).withFlags(Mutable)
        makeSymbolicAttrs = if (not attributes.isEmpty): Ident(_md) else: _scala_xml_Null
        val (attrResult, nsResult) =
            match (attributes.isEmpty, namespaces.isEmpty):
            case (True, True): (Nil, Nil)
            case (True, False): (scopeDef :: Nil, tmpScopeDef :: namespaces)
            case (False, True): (metadataDef :: attributes, Nil)
            case (False, False): (scopeDef :: metadataDef :: attributes, tmpScopeDef :: namespaces)

        body =
            mkXML(span.toSynthetic, False, pre, const(newlabel), makeSymbolicAttrs, Ident(_scope), empty, args)

        atSpan(span.toSynthetic)(new XMLBlock(nsResult, new XMLBlock(attrResult, body)))
