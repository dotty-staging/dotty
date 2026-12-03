# package dotty.tools
# package dotc
# package core
from scala.collection import mutable
from .util import NameTransformer
from .printing import Printer, Showable, Texts
from .Texts import Text
from .StdNames import nme, str
from java.nio.charset import StandardCharsets
from scala.annotation.internal import sharable
from .dotty.tools.dotc.util import Stats

object Names:
    from .NameKinds import *

    type PreName = Name | String
    """ Things that can be turned into names with `toTermName` and `toTypeName`.
        Decorators implements these as extension methods for strings.
    """

    type Designator = Name | Symbols.Symbol
    """ A common type of Name and Symbol"""

    abstract class Name extends Showable:
        """ A name is either a term name or a type name. Term names can be simple
            or derived. A simple term name is essentially an interned string stored
            in a name table. A derived term name adds a tag, and possibly a number
            or a further simple name to some other name.
        """
        derive CanEqual

        type ThisName <: Name
        """ A type for names of the same kind as this name"""

        def isTypeName: Boolean
        """ Is this name a type name?"""

        def isTermName: Boolean
        """ Is this name a term name?"""

        def toTypeName: TypeName
        """ This name converted to a type name"""

        def toTermName: TermName
        """ This name converted to a term name"""

        def asTypeName: TypeName
        """ This name downcasted to a type name"""

        def asTermName: TermName
        """ This name downcasted to a term name"""

        def asSimpleName: SimpleName
        """ This name downcasted to a simple term name"""

        def toSimpleName: SimpleName
        """ This name converted to a simple term name"""

        def mangled: ThisName
        """ This name converted to a simple term name and in addition
            with all symbolic operator characters expanded.
        """

        def mangledString: String
        """ Convert to string after mangling"""

        def length: Int
        """ This name's length"""

        def replace(f: PartialFunction[Name, Name]): ThisName
        """ Apply rewrite rule given by `f` to some part of this name, skipping and rewrapping
            other decorators.
            Stops at DerivedNames with infos of kind QualifiedInfo.
            If `f` does not apply to any part, return name unchanged.
        """

        open def replaceDeep(f: PartialFunction[Name, Name]): ThisName =
            """ Same as replace, but does not stop at DerivedNames with infos of kind QualifiedInfo."""
            replace:
                f.orElse:
                    case DerivedName(underlying, info: QualifiedInfo): underlying.replaceDeep(f).derived(info)

        def collect[T](f: PartialFunction[Name, T]): Option[T]
        """ If partial function `f` is defined for some part of this name, apply it
            in a Some, otherwise None.
            Stops at derived names whose kind has `definesNewName = true`.
        """

        def mapLast(f: SimpleName => SimpleName): ThisName
        """ Apply `f` to last simple term name making up this name"""

        def mapParts(f: SimpleName => SimpleName): ThisName
        """ Apply `f` to all simple term names making up this name"""

        def likeSpaced(name: Name): ThisName
        """ A name in the same (term or type) namespace as this name and
            with same characters as given `name`.
        """

        def derived(info: NameInfo): ThisName
        """ A derived name consisting of this name and the added info, unless it is
            already present in this name.
            @pre This name does not have a different info of the same kind as `info`.
        """

        open def derived(kind: ClassifiedNameKind): ThisName = derived(kind.info)
        """ A derived name consisting of this name and the info of `kind`"""

        def exclude(kind: NameKind): ThisName
        """ This name without any info of the given `kind`. Excepted, as always,
            is the underlying name part of a qualified name.
        """

        def `is`(kind: NameKind): Boolean
        """ Does this name contain an info of the given kind? Excepted, as always,
            is the underlying name part of a qualified name.
        """

        def debugString: String
        """ A string showing the internal structure of this name. By contrast, `toString`
            shows the name after conversion to a simple name.
        """

        open def toText(printer: Printer): Text = printer.toText(self)
        """ Convert name to text via `printer`."""

        def decode: ThisName
        """ Replace operator expansions by corresponding operator symbols."""

        def encode: ThisName
        """ Replace operator symbols by corresponding operator expansions"""

        def firstPart: SimpleName
        """ The first part of this (possible qualified) name"""

        def lastPart: SimpleName
        """ The last part of this (possible qualified) name"""

        open def ++(other: Name): ThisName = ++(other.toString)
        """ Append `other` to the last part of this name"""

        open def ++(other: String): ThisName = mapLast(n => termName(n.toString + other))

        def isEmpty: Boolean
        """ Is this name empty?"""

        open def startsWith(str: String, start: Int = 0): Boolean = firstPart.startsWith(str, start)
        """ Does (the first part of) this name starting at index `start` starts with `str`?"""

        open def endsWith(suffix: String): Boolean = lastPart.endsWith(suffix)
        """ Does (the last part of) this name end with `str`?"""

        open def endsWith(suffix: SimpleName): Boolean = lastPart.endsWith(suffix)
        # keep the default reference-based equality and hashcode, since names are interned

    abstract class TermName extends Name:
        """ Names for terms, can be simple or derived"""
        type ThisName = TermName
        override open def isTypeName: Boolean = False
        override open def isTermName: Boolean = True
        override open def toTermName: TermName = self
        override open def asTypeName: Nothing = raise new ClassCastException(s"{self} is not a type name")
        override open def asTermName: TermName = self
        @sharable private var myTypeName: TypeName | Null := None  # because it is only modified in the synchronized block of toTypeName.

        # Note: no @volatile needed since type names are immutable and therefore safely published

        override open def toTypeName: TypeName =
            if myTypeName == None: synchronized(if myTypeName == None: myTypeName := new TypeName(self))
            myTypeName.nn

        override open def likeSpaced(name: Name): TermName = name.toTermName
        open def info: NameInfo = SimpleNameKind.info
        open def underlying: TermName = unsupported("underlying")
        @sharable private val derivedNames = mutable.Map.empty[NameInfo, DerivedName]  # because of synchronized block in `add`

        private def add(info: NameInfo): TermName =
            synchronized:
                match derivedNames.get(info):
                case Some(dnOpt): dnOpt
                case `None`:
                    derivedName = DerivedName(self, info)
                    derivedNames(info) := derivedName
                    derivedName

        private def rewrap(underlying: TermName) =
            if (underlying `eq` self.underlying): self else: underlying.add(info)

        override open def derived(info: NameInfo): TermName =
            thisKind = self.info.kind
            thatKind = info.kind
            if (thisKind.tag < thatKind.tag or thatKind.definesNewName): add(info)
            else if (thisKind.tag > thatKind.tag): rewrap(underlying.derived(info))
            else:
                assert(info == self.info)
                self

        private def shadows(kind: NameKind, shadowed: NameKind): Boolean =
            """ Is it impossible that names of kind `kind` also qualify as names of kind `shadowed`?"""
            kind.tag < shadowed.tag or kind.definesQualifiedName
            or kind.definesNewName and not shadowed.definesQualifiedName

        override open def exclude(kind: NameKind): TermName =
            thisKind = self.info.kind
            if (shadows(thisKind, kind)): self
            else if (thisKind.tag > kind.tag): rewrap(underlying.exclude(kind))
            else: underlying

        override open def `is`(kind: NameKind): Boolean =
            thisKind = self.info.kind
            (thisKind `eq` kind) or #[ `eq` since NameKind has no `equals` override; avoids the virtual dispatch on this hot path ]# not shadows(thisKind, kind) and underlying.`is`(kind)

        @sharable private var myMangledString: String | Null := None  # because it's just a cache for performance
        @sharable private var myMangled: ThisName | Null := None  # because it's just a cache for performance
        #[protected[Names]]# def mangle: ThisName
        def mangled: ThisName = initialize(myMangled, myMangled := _, mangle)

        def mangledString: String =
            initialize(myMangledString, myMangledString := _, qualToString(_.mangledString, _.mangled.toString))

        def split: (TermName, TermName, String)
        """ If this a qualified name, split it into underlying, last part, and separator
            Otherwise return an empty name, the name itself, and ""
        """

        open def qualToString(f1: TermName => String, f2: TermName => String): String =
            """ Convert to string as follows. If this is a qualified name
                `<first> <sep> <last>`, the sanitized version of `f1(<first>) <sep> f2(<last>)`.
                Otherwise `f2` applied to this name.
            """
            val (first, last, sep) = split
            if (first.isEmpty): f2(last) else: str.sanitize(f1(first) + sep + f2(last))

    class SimpleName #[private[Names]]# (private val value: String) extends TermName:
        """ A simple name is essentially an interned string"""
        override def length: Int = value.length

        def apply(n: Int): Char = value.charAt(n)
        """ The n-th character"""

        def exists(p: Char => Boolean): Boolean = value.exists(p)
        """ A character in this name satisfies predicate `p`"""

        def forall(p: Char => Boolean): Boolean = value.forall(p)
        """ All characters in this name satisfy predicate `p`"""

        def contains(ch: Char): Boolean = value.contains(ch)
        """ The name contains given character `ch`"""

        def lastIndexOf(ch: Char, start: Int = length - 1): Int = value.lastIndexOf(ch, start)
        """ The index of the last occurrence of `ch` in this name which is at most `start`."""

        def lastIndexOfSlice(str: String): Int = value.lastIndexOf(str)
        """ The index of the last occurrence of `str` in this name"""

        def slice(`from`: Int, end: Int): SimpleName = termName(value.substring(`from`, end))
        """ A slice of this name making up the characters between `from` and `until` (exclusive)"""

        def drop(n: Int): SimpleName = slice(n, length)
        def take(n: Int): SimpleName = slice(0, n)
        def dropRight(n: Int): SimpleName = slice(0, length - n)
        def takeRight(n: Int): SimpleName = slice(length - n, length)

        def sliceToString(`from`: Int, end: Int): String = value.substring(`from`, end)
        """ Same as slice, but as a string"""

        def head: Char = value.charAt(0)
        def last: Char = value.charAt(length - 1)

        def toUTF8Bytes(): Array[Byte] =
            if length == 0: Array.emptyByteArray else: value.getBytes(StandardCharsets.UTF_8)

        override def asSimpleName: SimpleName = self
        override def toSimpleName: SimpleName = self
        override def mangle: SimpleName = encode

        override def replace(f: PartialFunction[Name, Name]): ThisName =
            if (f.isDefinedAt(self)): likeSpaced(f(self)) else: self

        override def collect[T](f: PartialFunction[Name, T]): Option[T] = f.lift(self)
        override def mapLast(f: SimpleName => SimpleName): SimpleName = f(self)
        override def mapParts(f: SimpleName => SimpleName): SimpleName = f(self)
        override def split: (TermName, SimpleName, String) = (EmptyTermName, self, "")

        override def encode: SimpleName =
            if (self `eq` StdNames.nme.CONSTRUCTOR) or (self `eq` StdNames.nme.STATIC_CONSTRUCTOR): self
            else: NameTransformer.encode(self)

        override def decode: SimpleName = NameTransformer.decode(self)
        override def isEmpty: Boolean = length == 0
        override def startsWith(str: String, start: Int): Boolean = value.startsWith(str, start)
        override def endsWith(suffix: String): Boolean = value.endsWith(suffix)
        override def endsWith(suffix: SimpleName): Boolean = value.endsWith(suffix.value)
        override def firstPart: SimpleName = self
        override def lastPart: SimpleName = self
        override def toString: String = value
        override def debugString: String = value
        def compareTo(other: SimpleName): Int = value.compareTo(other.value)

    class TypeName #[private[Names]]# (val toTermName: TermName) extends Name:
        type ThisName = TypeName
        override def isTypeName: Boolean = True
        override def isTermName: Boolean = False
        override def toTypeName: TypeName = self
        override def asTypeName: TypeName = self
        override def asTermName: Nothing = raise new ClassCastException(s"{self} is not a term name")
        override def asSimpleName: SimpleName = toTermName.asSimpleName
        override def toSimpleName: SimpleName = toTermName.toSimpleName
        override def mangled: TypeName = toTermName.mangled.toTypeName
        override def mangledString: String = toTermName.mangledString
        override def length: Int = toTermName.length
        override def replace(f: PartialFunction[Name, Name]): ThisName = toTermName.replace(f).toTypeName
        override def collect[T](f: PartialFunction[Name, T]): Option[T] = toTermName.collect(f)
        override def mapLast(f: SimpleName => SimpleName): TypeName = toTermName.mapLast(f).toTypeName
        override def mapParts(f: SimpleName => SimpleName): TypeName = toTermName.mapParts(f).toTypeName
        override def likeSpaced(name: Name): TypeName = name.toTypeName
        override def derived(info: NameInfo): TypeName = toTermName.derived(info).toTypeName
        override def exclude(kind: NameKind): TypeName = toTermName.exclude(kind).toTypeName
        override def `is`(kind: NameKind): Boolean = toTermName.`is`(kind)
        override def isEmpty: Boolean = toTermName.isEmpty
        override def encode: TypeName = toTermName.encode.toTypeName
        override def decode: TypeName = toTermName.decode.toTypeName
        override def firstPart: SimpleName = toTermName.firstPart
        override def lastPart: SimpleName = toTermName.lastPart
        override def toString: String = toTermName.toString
        override def debugString: String = toTermName.debugString + "/T"

    class DerivedName #[private[Names]]# (override val underlying: TermName, override val info: NameInfo) extends TermName:
        """ A term name that's derived from an `underlying` name and that
            adds `info` to it.
        """
        override def asSimpleName: Nothing =
            raise new UnsupportedOperationException(s"{debugString} is not a simple name")

        override def toSimpleName: SimpleName = termName(toString)
        override def mangle: SimpleName = encode.toSimpleName
        override def length: Int = toString.length

        override def replace(f: PartialFunction[Name, Name]): ThisName =
            if (f.isDefinedAt(self)): likeSpaced(f(self))
            else:
                match info:
                case (qual: QualifiedInfo): self
                case _: underlying.replace(f).derived(info)

        override def collect[T](f: PartialFunction[Name, T]): Option[T] =
            if (f.isDefinedAt(self)): Some(f(self))
            else:
                match info:
                case (qual: QualifiedInfo): `None`
                case _: underlying.collect(f)

        override def mapLast(f: SimpleName => SimpleName): ThisName =
            match info:
            case (qual: QualifiedInfo): underlying.derived(qual.map(f))
            case _: underlying.mapLast(f).derived(info)

        override def mapParts(f: SimpleName => SimpleName): ThisName =
            match info:
            case (qual: QualifiedInfo): underlying.mapParts(f).derived(qual.map(f))
            case _: underlying.mapParts(f).derived(info)

        override def split: (TermName, TermName, String) =
            match info:
            case (info: QualifiedInfo):
                (underlying, info.name, info.kind.asInstanceOf[QualifiedNameKind].separator)
            case _:
                val (prefix, suffix, separator) = underlying.split
                (prefix, suffix.derived(info), separator)

        override def isEmpty: Boolean = False
        override def encode: ThisName = underlying.encode.derived(info.map(NameTransformer.encode))  # encodes <init>
        override def decode: ThisName = underlying.decode.derived(info.map(_.decode))
        override def firstPart: SimpleName = underlying.firstPart

        override def lastPart: SimpleName =
            match info:
            case (qual: QualifiedInfo): qual.name
            case _: underlying.lastPart

        @sharable private var myToString: String | Null := None
        override def toString: String = initialize(myToString, myToString := _, info.mkString(underlying))
        override def debugString: String = s"{underlying.debugString}[{info}]"

    object DerivedName:
        def unapply(n: Name): Option[(TermName, NameInfo)] =
            match n:
            case (dn: DerivedName): Some((dn.underlying, dn.info))
            case _: `None`

    val EmptyTermName: SimpleName = new SimpleName("")
    """ The term name represented by the empty string"""

    @sharable private val nameTable: mutable.Map[String, SimpleName] =  # because it's only mutated in enterIfNew which is synchronized
        new mutable.HashMap[String, SimpleName](initialCapacity = 0x10000, loadFactor = 2.0)
    """ Hashtable for finding term names quickly."""

    nameTable("") := EmptyTermName

    private def enterIfNew(str: String): SimpleName =
        synchronized:
            Stats.record("NameTable.get")
            match nameTable.get(str):
            case Some(n): n
            case `None`:
                Stats.record("NameTable.add")
                res = SimpleName(str)
                nameTable(str) := res
                res

    def termName(bs: Array[Byte], offset: Int, len: Int): SimpleName =
        """ Create a term name from the UTF8 encoded bytes in bs[offset..offset+len-1]."""
        str = new String(bs, offset, len, StandardCharsets.UTF_8)
        termName(str)

    def typeName(bs: Array[Byte], offset: Int, len: Int): TypeName =
        """ Create a type name from the UTF8 encoded bytes in bs[offset..offset+len-1]."""
        termName(bs, offset, len).toTypeName

    def termName(s: String): SimpleName =
        """ Create a term name from a sequence of characters."""
        enterIfNew(s)

    def typeName(s: String): TypeName =
        """ Create a type name from a sequence of characters"""
        termName(s).toTypeName

    val EmptyTypeName: TypeName = EmptyTermName.toTypeName
    """ The type name represented by the empty string"""

    witness val NameOrdering: Ordering[Name] =
        new Ordering[Name]:
            private def compareInfos(x: NameInfo, y: NameInfo): Int =
                if (x.kind.tag != y.kind.tag): x.kind.tag - y.kind.tag
                else:
                    match x:
                    case (x: QualifiedInfo):
                        match y:
                        case (y: QualifiedInfo): x.name.compareTo(y.name)
                    case (x: NumberedInfo):
                        match y:
                        case (y: NumberedInfo): x.num - y.num
                    case _:
                        assert(x == y)
                        0

            private def compareTermNames(x: TermName, y: TermName): Int =
                match x:
                case (x: SimpleName):
                    match y:
                    case (y: SimpleName): x.compareTo(y)
                    case _: -1
                case DerivedName(xPre, xInfo):
                    match y:
                    case DerivedName(yPre, yInfo):
                        s = compareInfos(xInfo, yInfo)
                        if (s == 0): compareTermNames(xPre, yPre) else: s
                    case _: 1

            def compare(x: Name, y: Name): Int =
                if (x.isTermName and y.isTypeName): 1
                else if (x.isTypeName and y.isTermName): -1
                else if (x `eq` y): 0
                else: compareTermNames(x.toTermName, y.toTermName)
