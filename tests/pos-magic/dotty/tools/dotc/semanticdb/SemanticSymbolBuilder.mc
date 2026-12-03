# package dotty.tools
# package dotc
# package semanticdb
from .core.Contexts import *
from .core.Symbols import *
from .core.Flags import *
from .core.Flags import Synthetic
from .core.TypeErrors import MissingType
from .core.NameOps import *
from .core.Names import *
from .core.StdNames import tpnme
from .Scala3 import *, witness *
from scala.annotation import tailrec
from scala.collection import mutable

# The API here is a little tricky because it's used both as a stateful builder with local symbols,
# and for non-local symbols that do not need any state through the companion object.

private[semanticdb] open class SemanticSymbolBuilder:
    from .SemanticSymbolBuilder import *
    private var nextLocalIdx: Int := 0

    private val locals = mutable.Map.empty[Symbol, Int]
    """ The index of a local symbol"""

    private val symsAtOffset = mutable.Map.empty[Int, Set[Symbol]].withDefault(_ => Set.empty[Symbol])
    """ The local symbol(s) starting at given offset"""

    open def symbolName(sym: Symbol)(using Context): String =
        b = StringBuilder(20)
        addSymName(b, sym, Some(self))
        b.toString

    open def symbolName(sym: FakeSymbol)(using Context): String =
        b = StringBuilder(20)
        match sym:
        case (sym: WildcardTypeSymbol):
            addSymName(b, sym.owner, Some(self))
            b.append(c'[')
            addName(b, sym.name)
            b.append(c']')
        case (sym: TermParamRefSymbol):
            addSymName(b, sym.owner, Some(self))
            b.append(c'(')
            addName(b, sym.name)
            b.append(c')')
        case (sym: TypeParamRefSymbol):
            addSymName(b, sym.owner, Some(self))
            b.append(c'[')
            addName(b, sym.name)
            b.append(c']')
        case (sym: RefinementSymbol): addLocalSymName(b)
        b.toString

    open def funParamSymbol(sym: Symbol)(using Context): Name => Option[String] =
        if sym.isGlobal:
            funSymbol = symbolName(sym)
            name => Some(s"{funSymbol}({name})")
        else:
            # Fall back to paramSymss: synthetic apply params of local case classes may not be in
            # `locals` yet (https://github.com/scala/scala3/issues/26521).
            name =>
                locals.keys.find(local => local.isTerm and local.owner == sym and local.name == name).map(local => Symbols.LocalPrefix + locals(local)).orElse:
                    sym.paramSymss.flatten.find(p => p.isTerm and p.name == name).map(symbolName)

    private def addLocalSymName(b: StringBuilder): Unit =
        idx = nextLocalIdx
        nextLocalIdx += 1
        b.append(Symbols.LocalPrefix).append(idx)

    private def localIdx(sym: Symbol)(using Context): Int =
        """ The index of local symbol `sym`. Symbols with the same name and
           the same starting position have the same index.
        """
        startPos =
            # assert(sym.span.exists, s"$sym should have a span")
            if sym.span.exists: Some(sym.span.start) else: `None`

        @tailrec def computeLocalIdx(sym: Symbol): Int =
            match locals.get(sym):
            case Some(idx): idx
            case `None`:
                match ([found for pos in startPos for syms in symsAtOffset.get(pos) for found in syms.find(_.name == sym.name)]):
                case Some(other): computeLocalIdx(other)
                case `None`:
                    idx = nextLocalIdx
                    nextLocalIdx += 1
                    locals(sym) := idx
                    startPos.foreach(pos => symsAtOffset(pos) += sym)
                    idx
        end computeLocalIdx

        computeLocalIdx(sym)
    end localIdx

private[semanticdb] object SemanticSymbolBuilder:
    def inverseSymbol(sym: String)(using ctx: Context): List[Symbol] =
        def stripBackticks(s: String): String = s.stripPrefix("`").stripSuffix("`")
        from .Scala3.StringOps import *
        defns = ctx.definitions
        from .defns import *

        def loop(s: String): List[Symbol] =
            if not s.isSymbol or s.isRootPackage: RootPackage :: Nil
            else if s.isEmptyPackage: EmptyPackageVal :: Nil
            else if s.isPackage:
                try:
                    pkg = s.split(c'/').map(stripBackticks).mkString(".")
                    requiredPackage(pkg) :: Nil
                except Exception: Nil
            else:
                val (desc, parent) = DescriptorParser(s)
                parentSymbol = loop(parent)

                def tryMember(sym: Symbol): List[Symbol] =
                    match sym:
                    case NoSymbol: Nil
                    case owner:
                        match desc:
                        case Descriptor.`None`: Nil
                        case Descriptor.Type(value):
                            typeSym = owner.info.decl(typeName(value)).symbol
                            # Semanticdb describes java static members as a reference from type
                            #   while scalac puts static members into synthetic companion class - term
                            # To avoid issues with resolving static members return type and term in case of Java type
                            # Example:
                            #   `java/nio/file/Files#exists()` - `exists` is a member of type `Files#`
                            #   however in scalac this method is defined only in `module Files`
                            #[*
                             * Looks like decl doesn't work for:
                             *  package a:
                             *   implicit class <<A>> (i: Int):
                             *      def inc = i + 1
                            ]#
                            if typeSym.`is`(JavaDefined): typeSym :: owner.info.decl(termName(value)).symbol :: Nil
                            else if typeSym == NoSymbol: owner.info.member(typeName(value)).symbol :: Nil
                            else: typeSym :: Nil
                        case Descriptor.Term(value):
                            outSymbol = owner.info.decl(termName(value)).symbol
                            if outSymbol.exists: outSymbol :: Nil
                            else if owner.`is`(Package):
                                # Fallback for type companion objects,
                                # e.g.
                                # ```File.scala
                                # package a
                                # type Cow = Int
                                # object Cow
                                # ```
                                # `ScalaTopLevelMtags` emits `a/Cow.`
                                # but the symbol we look for is `a/File$package/Cow.`
                                # (look: tests.pc.CompletionWorkspaceSuite.type-apply)
                                owner.info.decls.filter(s => s.isPackageObject and s.name.stripModuleClassSuffix.show.endsWith("$package")).flatMap:
                                    tryMember
                            else: Nil
                        case Descriptor.Package(value): owner.info.decl(termName(value)).symbol :: Nil
                        case Descriptor.Parameter(value):
                            # TODO - need to check how to implement this properly
                            # owner.paramSymss.flatten.filter(_.name.containsName(value))
                            Nil
                        case Descriptor.TypeParameter(value):
                            # TODO - need to check how to implement this properly
                            # owner.typeParams.filter(_.name.containsName(value))
                            Nil
                        case Descriptor.Method(value, _):
                            owner.info.decl(termName(value)).alternatives.iterator.map(_.symbol).filter(sym => symbolName(sym) == s).toList
                end tryMember

                parentSymbol.flatMap(tryMember)

        try:
            res = loop(sym)
            res.filterNot(_ == NoSymbol)
        except Exception as e: Nil
    end inverseSymbol

    private def addName(b: StringBuilder, name: Name): Unit =
        str = name.toString.unescapeUnicode
        if str.isJavaIdent: b.append(str) else: b.append(c'`').append(str).append(c'`')

    private def addSymName(b: StringBuilder, sym: Symbol, sb: Option[SemanticSymbolBuilder])(using Context): Unit =
        """ Add semanticdb name of the given symbol to string builder"""
        def addOwner(owner: Symbol): Unit =
            if not owner.isRoot:
                # Skip synthetic refinement class so refinement members get the type alias as owner
                # e.g. User#name(). instead of User#`<refinement>`#name().
                if owner.name == tpnme.REFINE_CLASS: addOwner(owner.owner) else: addSymName(b, owner, sb)

        def addOverloadIdx(initSym: Symbol): Unit =
            # revert from the compiler-generated overload of the signature polymorphic method
            sym = initSym.originalSignaturePolymorphic.symbol.orElse(initSym)

            decls =
                decls0 = sym.owner.info.decls.lookupAll(sym.name)
                if sym.owner.isAllOf(JavaModule): decls0 ++ sym.owner.companionClass.info.decls.lookupAll(sym.name)
                else: decls0
            end decls

            alts =
                decls.filter(_.isOneOf(Method | Mutable)).toList.reverse.partition(not _.`is`(Synthetic)).toList.flatten

            def find(filter: Symbol => Boolean) =
                match alts:
                case notSym :: rest if not filter(notSym):
                    idx = rest.indexWhere(filter)
                    if idx >= 0: b.append(c'+').append(idx + 1)
                case _: ()
            end find

            try:
                sig = sym.signature
                targetName = sym.targetName
                find(sym => sym.signature == sig and sym.targetName == targetName)
            except Throwable as _ex_ :
                # sym.signature might not exist
                # this solves tests/best-effort/compiler-semanticdb-crash
                match _ex_ :
                case (_: MissingType) if ctx.usedBestEffortTasty: ()
                case _: raise

        @tailrec def addDescriptor(sym: Symbol): Unit =
            if sym.`is`(ModuleClass): addDescriptor(sym.sourceModule)
            else if sym.`is`(TypeParam):
                b.append(c'[')
                addName(b, sym.name)
                b.append(c']')
            else if sym.`is`(Param):
                b.append(c'(')
                addName(b, sym.name)
                b.append(c')')
            else if sym.isRoot: b.append(Symbols.RootPackage)
            else if sym.isEmptyPackage: b.append(Symbols.EmptyPackage)
            else if sym.isScala2PackageObject: b.append(Symbols.PackageObjectDescriptor)
            else:
                addName(b, sym.name)
                if sym.`is`(Package): b.append(c'/')
                else if sym.isType or sym.isAllOf(JavaModule): b.append(c'#')
                else if sym.`is`(Method) or (sym.`is`(Mutable) and not sym.`is`(JavaDefined)) and (not sym.`is`(StableRealizable) or sym.isConstructor):
                    b.append(c'(')
                    addOverloadIdx(sym)
                    b.append(").")
                else: b.append(c'.')

        match sb:
        case Some(sb) if sym.exists and not sym.isGlobal:
            b.append(Symbols.LocalPrefix).append(sb.localIdx(sym))
        case _ if sym.exists:
            addOwner(sym.owner)
            addDescriptor(sym)
        case _: ()
    end addSymName

    def symbolName(sym: Symbol)(using Context): String =
        b = StringBuilder(20)
        addSymName(b, sym, `None`)
        b.toString
